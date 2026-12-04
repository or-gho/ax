type config =
  { host : string
  ; port : int
  ; max_header_bytes : int
  ; max_body_bytes : int
  ; read_timeout_ms : int
  ; write_timeout_ms : int
  ; idle_timeout_ms : int
  ; shutdown_grace_ms : int
  ; shutdown_timeout_ms : int
  ; tls : Tls.config option
  ; workers : int
  ; ws_ping_interval_ms : int
  ; ws_pong_timeout_ms : int
  ; max_ws_connections : int
  ; max_upgraded_connections : int
  ; stream_bodies : bool
  }

let default =
  { host = "127.0.0.1"
  ; port = 8080
  ; max_header_bytes = 16384
  ; max_body_bytes = 10485760
  ; read_timeout_ms = 5000
  ; write_timeout_ms = 5000
  ; idle_timeout_ms = 60000
  ; shutdown_grace_ms = 10000
  ; shutdown_timeout_ms = max_int
  ; tls = None
  ; workers = max 1 (Domain.recommended_domain_count ())
  ; ws_ping_interval_ms = 30000
  ; ws_pong_timeout_ms = 10000
  ; max_ws_connections = 10000
  ; max_upgraded_connections = max_int
  ; stream_bodies = false
  }
;;

let default_config = default
let stream_bodies config = config.stream_bodies
let with_stream_bodies b config = { config with stream_bodies = b }
let ws_ping_interval_ms config = config.ws_ping_interval_ms
let ws_pong_timeout_ms config = config.ws_pong_timeout_ms
let max_ws_connections config = config.max_ws_connections
let max_upgraded_connections config = config.max_upgraded_connections
let with_ws_ping_interval_ms ms config = { config with ws_ping_interval_ms = ms }
let with_ws_pong_timeout_ms ms config = { config with ws_pong_timeout_ms = ms }
let with_max_ws_connections n config = { config with max_ws_connections = n }
let with_max_upgraded_connections n config = { config with max_upgraded_connections = n }
let shutdown_timeout_ms config = config.shutdown_timeout_ms
let with_shutdown_timeout_ms ms config = { config with shutdown_timeout_ms = ms }

let validate config =
  if config.port < 0 || config.port > 65535
  then Error "port must be in 0..65535"
  else if config.max_header_bytes <= 0
  then Error "max_header_bytes must be positive"
  else if config.max_body_bytes < 0
  then Error "max_body_bytes must be >= 0"
  else if config.read_timeout_ms <= 0
  then Error "read_timeout_ms must be positive"
  else if config.write_timeout_ms <= 0
  then Error "write_timeout_ms must be positive"
  else if config.idle_timeout_ms < 0
  then Error "idle_timeout_ms must be >= 0 (0 disables)"
  else if config.shutdown_grace_ms < 0
  then Error "shutdown_grace_ms must be >= 0"
  else if config.shutdown_timeout_ms < 0
  then Error "shutdown_timeout_ms must be >= 0"
  else if config.workers < 1
  then Error "workers must be >= 1"
  else if config.ws_ping_interval_ms < 0
  then Error "ws_ping_interval_ms must be >= 0 (0 disables pings)"
  else if config.ws_pong_timeout_ms <= 0
  then Error "ws_pong_timeout_ms must be positive"
  else if config.max_ws_connections < 0
  then Error "max_ws_connections must be >= 0 (0 disables upgrades)"
  else if config.max_upgraded_connections < 0
  then Error "max_upgraded_connections must be >= 0 (0 disables upgrades)"
  else Ok config
;;

(* ---------------- fixed N-domain worker pool ---------------- *)

(* [Poller] id == fd: listener and connection descriptors are registered
   under their own descriptor number, so ready events map straight back
   into [conns]. *)
type worker_conn =
  { fd : Unix.file_descr
  ; c : Connection.t
  ; rbuf : bytes
  ; mutable last_read : float
  ; mutable last_write : float
  ; mutable reg_wr : bool
  }

(* Admission gate for protocol upgrades (WebSocket etc.). The cap is
   [max_ws_connections] across all workers; upgraded fds are multiplexed
   on each worker's [Poller] by [Ws_reactor] — no per-socket Domain is
   spawned. [acquire] runs at dispatch time (before the 101 is
   serialized); the reactor calls [release] exactly once when the
   upgraded connection finally closes, or [Connection.close] releases it
   if the connection dies before handoff. *)
type upgrade_pool = { gate : Connection.upgrade_gate }

let make_upgrade_gate max_upgrades : Connection.upgrade_gate =
  let lock = Mutex.create () in
  let count = ref 0 in
  { acquire =
      (fun () ->
        Mutex.protect lock (fun () ->
          if !count < max_upgrades
          then (
            incr count;
            true)
          else false))
  ; release = (fun () -> Mutex.protect lock (fun () -> decr count))
  }
;;

let make_upgrade_pool max_upgrades = { gate = make_upgrade_gate max_upgrades }
let io_error msg = Error (Ax_types.Error.Io { message = msg })

let is_would_block = function
  | Unix.Unix_error (e, _, _) -> e = Unix.EAGAIN || e = Unix.EWOULDBLOCK
  | _ -> false
;;

(* Disables Nagle on an accepted client socket so small responses are not
   delayed up to 40 ms waiting for ACK clocking. Unix-domain sockets reject
   the option; that is ignored. *)
let configure_client_socket fd =
  try Unix.setsockopt fd Unix.TCP_NODELAY true with
  | Unix.Unix_error _ -> ()
;;

let bind_socket host port =
  try
    let sock = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
    Unix.setsockopt sock Unix.SO_REUSEADDR true;
    (try Unix.setsockopt sock Unix.SO_REUSEPORT true with
     | _ -> ());
    Unix.bind sock (Unix.ADDR_INET (Unix.inet_addr_of_string host, port));
    Unix.listen sock 128;
    Unix.set_nonblock sock;
    Ok sock
  with
  | Unix.Unix_error (e, _, _) -> io_error (Unix.error_message e)
  | Invalid_argument _ -> io_error ("invalid host: " ^ host)
;;

(* Binds [workers] listener sockets to the same port. When [port = 0] the
   first bind obtains the ephemeral port and the rest reuse it via
   SO_REUSEPORT, so the kernel load-balances accepts across workers. *)
let open_listeners host port workers =
  match bind_socket host port with
  | Error _ as e -> e
  | Ok first ->
    let actual =
      match Unix.getsockname first with
      | Unix.ADDR_INET (_, p) -> p
      | _ -> port
    in
    let rec loop n acc =
      if n <= 1
      then Ok (List.rev (first :: acc))
      else (
        match bind_socket host actual with
        | Error _ as e ->
          List.iter
            (fun fd ->
               try Unix.close fd with
               | _ -> ())
            (first :: acc);
          e
        | Ok fd -> loop (n - 1) (fd :: acc))
    in
    loop workers []
;;

(* Vectored flush of the Connection's pending slices: a single [writev]
   per batch, advancing past whatever was written. Returns [false] when
   the socket is dead. *)
let drain_conn kfd =
  let view = Connection.writev_view kfd.c in
  let rec pull () =
    let n = Connection.pending_writev kfd.c in
    if n = 0
    then (
      (* Nothing pending: run drain side effects once (stream refill or
         state advance), then stop if the connection is still empty. *)
      Connection.out_advance kfd.c 0;
      if Connection.readable kfd.c > 0 then pull () else true)
    else (
      match
        try Ok (Writev.writev_arrays kfd.fd view.wv_d view.wv_o view.wv_l n) with
        | _ -> Error ()
      with
      | Error () -> false
      | Ok w when w <= 0 -> true
      | Ok w ->
        kfd.last_write <- Unix.gettimeofday ();
        Connection.out_advance kfd.c w;
        pull ())
  in
  pull ()
;;

(* Returns [false] when the connection must be closed (EOF or I/O error). *)
let service_read kfd =
  match
    try Ok (Unix.read kfd.fd kfd.rbuf 0 (Bytes.length kfd.rbuf)) with
    | e when is_would_block e -> Error `Again
    | _ -> Error `Closed
  with
  | Ok 0 -> false
  | Ok n ->
    kfd.last_read <- Unix.gettimeofday ();
    Connection.feed kfd.c kfd.rbuf ~off:0 ~len:n;
    drain_conn kfd
  | Error `Again -> true
  | Error `Closed -> false
;;

let close_conn poller conns kfd =
  Poller.remove poller kfd.fd;
  Connection.close kfd.c;
  (try Unix.close kfd.fd with
   | _ -> ());
  Hashtbl.remove conns (Poller.descr_of_fd kfd.fd)
;;

(* Per-worker reusable response serialization slab: packed via
   [Connection]'s [~write_slab] path so steady-state keep-alive responses
   avoid a per-response [Bytes.t] allocation. 32 KiB covers many pipelined
   responses per checkout; overflow falls back to [serialize]. *)
let write_slab_size = 32 * 1024

(* Socket refill for pull-based request bodies: reads [fd] into [rbuf] and
   appends to the connection's input buffer. Non-blocking reads that hit
   EAGAIN wait on [Unix.select] up to [timeout_ms]; a silent peer past the
   deadline surfaces as [`Timeout] so the body pull fails cleanly. *)
let body_source fd timeout_ms rbuf c touch =
  fun () ->
  let rec read_retry () =
    try Ok (Unix.read fd rbuf 0 (Bytes.length rbuf)) with
    | Unix.Unix_error (Unix.EINTR, _, _) -> read_retry ()
    | e -> Error e
  in
  let rec attempt () =
    match read_retry () with
    | Ok 0 -> `Eof
    | Ok n ->
      (* [feed] during [Handling] only buffers: the pull loop drains
           [inbuf] itself, so no re-entrant pump runs here. *)
      touch ();
      Connection.feed c rbuf ~off:0 ~len:n;
      `Ok
    | Error e when is_would_block e -> wait ()
    | Error _ -> `Eof
  and wait () =
    match
      try Ok (Unix.select [ fd ] [] [] (float_of_int timeout_ms /. 1000.)) with
      | Unix.Unix_error (Unix.EINTR, _, _) -> Error `Intr
      | Unix.Unix_error _ -> Error `Select
      | _ -> Error `Select
    with
    | Ok ([], _, _) -> `Timeout
    | Ok _ -> attempt ()
    | Error `Intr -> attempt ()
    | Error `Select -> `Error "socket wait failed"
  in
  attempt ()
;;

let rec accept_all poller listen_fd cfg app conns pool slab =
  match
    try Ok (Unix.accept listen_fd) with
    | e when is_would_block e -> Error `Again
    | _ -> Error `Closed
  with
  | Error _ -> ()
  | Ok (fd, _) ->
    Unix.set_nonblock fd;
    configure_client_socket fd;
    let limits =
      { Ax_http1.Limits.default with
        max_header_bytes = cfg.max_header_bytes
      ; max_body_bytes = cfg.max_body_bytes
      }
    in
    let now = Unix.gettimeofday () in
    let c =
      Connection.create
        ~limits
        ~upgrade_gate:pool.gate
        ~write_slab:slab
        ~stream_bodies:cfg.stream_bodies
        app
    in
    let rbuf = Bytes.create 65536 in
    let kfd = { fd; c; rbuf; last_read = now; last_write = now; reg_wr = false } in
    if cfg.stream_bodies
    then
      Connection.set_body_source
        c
        (body_source fd cfg.read_timeout_ms rbuf c (fun () ->
           kfd.last_read <- Unix.gettimeofday ()));
    Hashtbl.replace conns (Poller.descr_of_fd fd) kfd;
    Poller.add poller fd ~id:(Poller.descr_of_fd fd) ~read:true ~write:false;
    accept_all poller listen_fd cfg app conns pool slab
;;

(* Accepts and immediately closes pending connections; used while draining so
   a still-POLLIN listener cannot spin the worker loop. *)
let rec discard_pending listen_fd =
  match
    try Ok (Unix.accept listen_fd) with
    | _ -> Error ()
  with
  | Error _ -> ()
  | Ok (fd, _) ->
    (try Unix.close fd with
     | _ -> ());
    discard_pending listen_fd
;;

(* Per-connection inactivity deadline: pending output uses the write
   timeout, actively-pumped streams are exempt, keep-alive-idle connections
   use the (longer) idle timeout, everything else the read timeout. *)
let conn_timeouts cfg kfd =
  if Connection.readable kfd.c > 0
  then kfd.last_write, cfg.write_timeout_ms
  else if Connection.want_pump kfd.c
  then kfd.last_write, max_int
  else if Connection.state kfd.c = Connection.Keep_alive && cfg.idle_timeout_ms > 0
  then kfd.last_read, cfg.idle_timeout_ms
  else kfd.last_read, cfg.read_timeout_ms
;;

(* Closes every connection not actively servicing a request. *)
let close_idle poller conns =
  let idle = ref [] in
  Hashtbl.iter
    (fun fd kfd -> if not (Connection.in_flight kfd.c) then idle := fd :: !idle)
    conns;
  List.iter
    (fun fd ->
       match Hashtbl.find_opt conns fd with
       | Some kfd -> close_conn poller conns kfd
       | None -> ())
    !idle
;;

let close_all poller conns =
  let remaining = Hashtbl.fold (fun _ kfd acc -> kfd :: acc) conns [] in
  List.iter (fun kfd -> close_conn poller conns kfd) remaining
;;

(* Deadline sweep: close connections past their read/write/idle timeout. *)
let sweep_expired poller cfg conns =
  let now = Unix.gettimeofday () in
  let expired = ref [] in
  Hashtbl.iter
    (fun fd kfd ->
       let last, to_ms = conn_timeouts cfg kfd in
       if now -. last > float_of_int to_ms /. 1000. then expired := fd :: !expired)
    conns;
  List.iter
    (fun fd ->
       match Hashtbl.find_opt conns fd with
       | Some kfd -> close_conn poller conns kfd
       | None -> ())
    !expired
;;

(* Starts graceful drain: stop accepting on this worker's listener, close idle
   connections, signal the upgrade reactor to send close frames, and arm the
   drain deadline ([min shutdown_grace_ms shutdown_timeout_ms]) for in-flight
   requests and upgraded sockets. *)
let begin_drain ws cfg listen_fd drain_deadline poller conns =
  let drain_ms = min cfg.shutdown_grace_ms cfg.shutdown_timeout_ms in
  drain_deadline := Unix.gettimeofday () +. (float_of_int drain_ms /. 1000.);
  (try Unix.shutdown listen_fd Unix.SHUTDOWN_RECEIVE with
   | _ -> ());
  close_idle poller conns;
  Ws_reactor.begin_close ws
;;

(* One drain iteration: closes connections that went idle; returns [true] when
   the worker may stop (nothing left — HTTP and upgraded — or the grace
   deadline has passed). *)
let drain_step ws poller conns drain_deadline =
  close_idle poller conns;
  (Hashtbl.length conns = 0 && Ws_reactor.length ws = 0)
  || Unix.gettimeofday () > !drain_deadline
;;

(* Keeps the poller write-interest in sync with pending output: a
   connection only asks for POLLOUT/EPOLLOUT while it has bytes to
   flush, so level-triggered readiness cannot spin on a writable
   socket with an empty queue. *)
let sync_write poller kfd =
  let want = Connection.readable kfd.c > 0 in
  if want <> kfd.reg_wr
  then (
    Poller.modify poller kfd.fd ~id:(Poller.descr_of_fd kfd.fd) ~read:true ~write:want;
    kfd.reg_wr <- want)
;;

(* Hands an upgraded fd to the worker's [Ws_reactor]: the fd stays
   registered on the Poller and its handler runs as an effect-suspended
   computation on THIS domain — zero extra OS domains. Paired airlock:
   the HTTP [Connection] is closed and removed BEFORE socket ownership
   transfers (input leftovers are taken first), and the reactor calls
   [release] exactly once when the entry finally closes. *)
let handoff_upgrade ws pool poller conns kfd fn =
  let leftover = Connection.take_input kfd.c in
  Connection.close kfd.c;
  Hashtbl.remove conns (Poller.descr_of_fd kfd.fd);
  Ws_reactor.register ws ~fd:kfd.fd ~leftover fn ~release:(fun () -> pool.gate.release ())
;;

(* Services one ready connection flagged by [Poller] event [flags]. *)
let service_event ws pool poller conns kfd flags =
  let want_pump = Connection.want_pump kfd.c in
  if flags <> 0 || want_pump
  then (
    let hup = flags land (Poller.flag_error lor Poller.flag_hup) <> 0 in
    let alive =
      (if flags land Poller.flag_read <> 0 then service_read kfd else true)
      && if flags land Poller.flag_write <> 0 || want_pump then drain_conn kfd else true
    in
    (* A fully-flushed 101 hands the fd to the worker's upgrade reactor:
       [handoff_upgrade] removes it from the HTTP table BEFORE socket
       ownership transfers, so the fd is never double-serviced. *)
    if alive && Connection.state kfd.c = Connection.Upgraded
    then (
      match Connection.take_upgrade kfd.c with
      | Some fn -> handoff_upgrade ws pool poller conns kfd fn
      | None -> close_conn poller conns kfd)
    else if
      (hup && flags land Poller.flag_read = 0)
      || (not alive)
      || Connection.state kfd.c = Connection.Closed
    then close_conn poller conns kfd
    else sync_write poller kfd)
;;

(* Services every connection reported ready by [Poller.wait]; descriptors
   absent from the HTTP table belong to the upgrade reactor. *)
let service_events ws pool shutdown poller conns nready =
  for i = 0 to nready - 1 do
    let id = Poller.event_id poller i in
    let flags = Poller.event_flags poller i in
    match Hashtbl.find_opt conns id with
    | Some kfd -> service_event ws pool poller conns kfd flags
    | None -> Ws_reactor.service ws id flags
  done
;;

(* One poll-and-dispatch tick: computes the next deadline-bounded wait
   (including the reactor's heartbeat deadlines), waits on the poller
   (listener + connections are pre-registered), accepts (or discards
   while draining), and services ready connections. *)
let step_once ws cfg listen_fd conns draining app poller pool shutdown slab =
  let now = Unix.gettimeofday () in
  (* While draining, re-check [shutdown]/connection state at least every
     50 ms so a worker that missed the monitor's one-shot wakeup still
     exits promptly instead of sitting out a long idle timeout. *)
  let pollto = ref (if !draining then 50 else 250) in
  Hashtbl.iter
    (fun _ kfd ->
       let last, to_ms = conn_timeouts cfg kfd in
       let remain_ms = (last +. (float_of_int to_ms /. 1000.) -. now) *. 1000. in
       pollto := min !pollto (max 1 (int_of_float remain_ms));
       (* Active streams must be re-polled promptly even with no socket
         input: a generator yielding [Some ""] pauses pumping until the
         next [read_out], so cap the idle wait at 25 ms. *)
       if Connection.want_pump kfd.c then pollto := min !pollto 25)
    conns;
  (* Upgrade-reactor heartbeat deadlines bound the wait too. *)
  pollto := min !pollto (Ws_reactor.time_to_next ws now);
  Ws_reactor.sweep ws now;
  let nready = Poller.wait poller ~timeout_ms:!pollto in
  for i = 0 to nready - 1 do
    if
      Poller.event_id poller i = Poller.descr_of_fd listen_fd
      && Poller.event_flags poller i land Poller.flag_read <> 0
    then
      if !draining
      then discard_pending listen_fd
      else accept_all poller listen_fd cfg app conns pool slab
  done;
  service_events ws pool shutdown poller conns nready
;;

let worker_loop listen_fd cfg app shutdown register_poller pool =
  let conns = Hashtbl.create 64 in
  let poller = Poller.create () ~max_events:1024 in
  register_poller poller;
  Poller.add poller listen_fd ~id:(Poller.descr_of_fd listen_fd) ~read:true ~write:false;
  let ws =
    Ws_reactor.create
      poller
      ~ping_interval_ms:cfg.ws_ping_interval_ms
      ~pong_timeout_ms:cfg.ws_pong_timeout_ms
      ~max_outq_bytes:(4 * 1024 * 1024)
  in
  let stop = ref false in
  let draining = ref false in
  let drain_deadline = ref 0.0 in
  let slab = Bytes.create write_slab_size in
  while not !stop do
    if (not !draining) && shutdown ()
    then (
      draining := true;
      begin_drain ws cfg listen_fd drain_deadline poller conns);
    if !draining && Hashtbl.length conns = 0 && Ws_reactor.length ws = 0
    then stop := true
    else (
      step_once ws cfg listen_fd conns draining app poller pool shutdown slab;
      sweep_expired poller cfg conns;
      (* graceful drain: close connections that went idle, and stop once
         nothing is in flight or the grace deadline has passed. *)
      if !draining && drain_step ws poller conns drain_deadline
      then (
        close_all poller conns;
        Ws_reactor.close_all ws;
        stop := true))
  done;
  close_all poller conns;
  Ws_reactor.close_all ws;
  Poller.remove poller listen_fd;
  (try Unix.close listen_fd with
   | _ -> ());
  Poller.close poller
;;

let spawn_workers n f =
  assert (n > 0);
  let domains = List.init n (fun _ -> (Domain.spawn[@alert "-unsafe_multidomain-do_not_spawn_domains"]) f) in
  Array.of_list (List.map Domain.join domains)
;;

(* Shutdown monitor: once [shutdown] flips, wakes every registered
   worker poller so blocked [Poller.wait] calls return immediately.
   Runs on a Thread, not a Domain: it only sleeps and pokes eventfds,
   and an extra OCaml Domain would add STW GC pressure under load.
   Workers that register late or miss this single wake are still
   bounded — [step_once] caps [Poller.wait] at 250 ms (50 ms while
   draining) and re-checks [shutdown] every iteration. *)
let spawn_monitor shutdown poller_lock pollers =
  Thread.create
    (fun () ->
       try
         let rec loop () =
           if shutdown ()
           then Mutex.protect poller_lock (fun () -> List.iter Poller.wakeup !pollers)
           else (
             Unix.sleepf 0.01;
             loop ())
         in
         loop ()
       with
       | _ -> ())
    ()
;;

let serve ?(shutdown = fun () -> false) config app =
  (* Client disconnects must surface as EPIPE exceptions in the worker
     loops, never as process-fatal SIGPIPE (the runtime does not ignore
     it). Idempotent and process-global by nature of signals. *)
  (try Sys.Safe.set_signal Sys.sigpipe Sys.Signal_ignore with
   | _ -> ());
  match validate config with
  | Error msg -> Error (Ax_types.Error.Internal { message = msg })
  | Ok cfg ->
    (match cfg.tls with
     | Some _ ->
       Error (Ax_types.Error.Internal { message = "tls not implemented in phase 1" })
     | None ->
       (match open_listeners cfg.host cfg.port cfg.workers with
        | Error _ as e -> e
        | Ok fds ->
          (* Live pollers registered by workers so the monitor domain can
             wake every blocked [Poller.wait] the moment [shutdown] flips. *)
          let poller_lock = Mutex.create () in
          let pollers = ref [] in
          let register_poller p =
            Mutex.protect poller_lock (fun () -> pollers := p :: !pollers)
          in
          (* Shared across workers: caps concurrent upgraded connections;
             each worker multiplexes them on its own [Poller] via
             [Ws_reactor] — no per-socket Domain is spawned. *)
          let pool =
            make_upgrade_pool (min cfg.max_ws_connections cfg.max_upgraded_connections)
          in
          let domains =
            List.map
              (fun fd ->
                 (Domain.spawn[@alert "-unsafe_multidomain-do_not_spawn_domains"]) (fun () ->
                   worker_loop fd cfg app shutdown register_poller pool))
              fds
          in
          let monitor = spawn_monitor shutdown poller_lock pollers in
          List.iter Domain.join domains;
          Thread.join monitor;
          Ok ()))
;;

(* Cooperative shutdown: [run_until] is [serve] driven by an [Atomic.t]
   stop flag — flip it from any thread/domain and every worker poller is
   woken (via the shutdown monitor's [Poller.wakeup]) to begin draining:
   no new accepts, idle keep-alives close, in-flight requests finish, and
   upgraded sockets get a 1001 Going Away close, all bounded by
   [shutdown_timeout_ms]. *)
let run_until ?(shutdown = fun () -> false) ~stop config app =
  serve ~shutdown:(fun () -> Atomic.get stop || shutdown ()) config app
;;
