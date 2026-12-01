type config = {
  host : string;
  port : int;
  max_header_bytes : int;
  max_body_bytes : int;
  read_timeout_ms : int;
  write_timeout_ms : int;
  tls : Tls.config option;
  workers : int;
}

let default = {
  host = "127.0.0.1";
  port = 8080;
  max_header_bytes = Ax_http1.Limits.default.max_header_bytes;
  max_body_bytes = Ax_http1.Limits.default.max_body_bytes;
  read_timeout_ms = 5000;
  write_timeout_ms = 5000;
  tls = None;
  workers = max 1 (Domain.recommended_domain_count ());
}

let validate config =
  if config.port < 0 || config.port > 65535 then
    Error "port must be in 0..65535"
  else if config.max_header_bytes <= 0 then
    Error "max_header_bytes must be positive"
  else if config.max_body_bytes < 0 then
    Error "max_body_bytes must be >= 0"
  else if config.read_timeout_ms <= 0 then
    Error "read_timeout_ms must be positive"
  else if config.write_timeout_ms <= 0 then
    Error "write_timeout_ms must be positive"
  else if config.workers < 1 then
    Error "workers must be >= 1"
  else Ok config

(* ---------------- fixed N-domain worker pool ---------------- *)

(* poll(2) event masks (POSIX values; OCaml's Unix exposes no poll binding). *)
module Poll = struct
  let in_ = 0x001
  let out = 0x004
  let err = 0x008
  let hup = 0x010
  let nval = 0x020
end

external c_poll : Unix.file_descr array -> int array -> int -> int = "ax_poll"


type worker_conn = {
  fd : Unix.file_descr;
  c : Connection.t;
  rbuf : bytes;
  obuf : bytes;
  mutable opos : int;
  mutable olen : int;
  mutable last_read : float;
  mutable last_write : float;
}

let io_error msg = Error (Ax_types.Error.Io { message = msg })

let is_would_block = function
  | Unix.Unix_error (e, _, _) -> e = Unix.EAGAIN || e = Unix.EWOULDBLOCK
  | _ -> false

let bind_socket host port =
  try
    let sock = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
    Unix.setsockopt sock Unix.SO_REUSEADDR true;
    (try Unix.setsockopt sock Unix.SO_REUSEPORT true with _ -> ());
    Unix.bind sock (Unix.ADDR_INET (Unix.inet_addr_of_string host, port));
    Unix.listen sock 128;
    Unix.set_nonblock sock;
    Ok sock
  with
  | Unix.Unix_error (e, _, _) -> io_error (Unix.error_message e)
  | Invalid_argument _ -> io_error ("invalid host: " ^ host)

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
      if n <= 1 then Ok (List.rev (first :: acc))
      else
        match bind_socket host actual with
        | Error _ as e ->
          List.iter (fun fd -> (try Unix.close fd with _ -> ())) (first :: acc);
          e
        | Ok fd -> loop (n - 1) (fd :: acc)
    in
    loop workers []

(* Non-blocking write of pending output; [false] on hard error. *)
let flush_pending kfd =
  let rec loop () =
    if kfd.olen <= 0 then true
    else
      match
        (try Ok (Unix.write kfd.fd kfd.obuf kfd.opos kfd.olen)
         with e when is_would_block e -> Error `Would_block
              | _ -> Error `Closed)
      with
      | Ok n ->
        kfd.opos <- kfd.opos + n;
        kfd.olen <- kfd.olen - n;
        kfd.last_write <- Unix.gettimeofday ();
        loop ()
      | Error `Would_block -> true
      | Error `Closed -> false
  in
  loop ()

(* Pulls serialized responses out of the Connection state machine into the
   per-connection pending buffer, then flushes non-blockingly. *)
let drain_conn kfd =
  let rec pull () =
    if not (flush_pending kfd) then false
    else if kfd.olen > 0 then true
    else if Connection.readable kfd.c <= 0 && not (Connection.want_pump kfd.c)
    then true
    else begin
      let n =
        Connection.read_out kfd.c kfd.obuf ~off:0 ~len:(Bytes.length kfd.obuf)
      in
      if n <= 0 then
        (* [read_out] may have refilled the output buffer from an active
           stream without copying anything out; keep draining in that case. *)
        if Connection.readable kfd.c > 0 then pull () else true
      else begin
        kfd.opos <- 0;
        kfd.olen <- n;
        pull ()
      end
    end
  in
  pull ()

(* Returns [false] when the connection must be closed (EOF or I/O error). *)
let service_read kfd =
  match
    (try Ok (Unix.read kfd.fd kfd.rbuf 0 (Bytes.length kfd.rbuf))
     with e when is_would_block e -> Error `Again
          | _ -> Error `Closed)
  with
  | Ok 0 -> false
  | Ok n ->
    kfd.last_read <- Unix.gettimeofday ();
    Connection.feed kfd.c kfd.rbuf ~off:0 ~len:n;
    drain_conn kfd
  | Error `Again -> true
  | Error `Closed -> false

let close_conn conns kfd =
  Connection.close kfd.c;
  (try Unix.close kfd.fd with _ -> ());
  Hashtbl.remove conns kfd.fd

let rec accept_all listen_fd cfg app conns =
  match
    (try Ok (Unix.accept listen_fd)
     with e when is_would_block e -> Error `Again
          | _ -> Error `Closed)
  with
  | Error _ -> ()
  | Ok (fd, _) ->
    Unix.set_nonblock fd;
    (try Unix.setsockopt fd Unix.TCP_NODELAY true with _ -> ());
    let limits =
      {
        Ax_http1.Limits.default with
        max_header_bytes = cfg.max_header_bytes;
        max_body_bytes = cfg.max_body_bytes;
      }
    in
    let now = Unix.gettimeofday () in
    Hashtbl.replace
      conns fd
      {
        fd;
        c = Connection.create ~limits app;
        rbuf = Bytes.create 65536;
        obuf = Bytes.create 65536;
        opos = 0;
        olen = 0;
        last_read = now;
        last_write = now;
      };
    accept_all listen_fd cfg app conns

let worker_loop listen_fd cfg app shutdown =
  let conns = Hashtbl.create 64 in
  let stop = ref false in
  while not !stop do
    if shutdown () then stop := true
    else begin
      let now = Unix.gettimeofday () in
      let pollto = ref 250 in
      Hashtbl.iter
        (fun _ kfd ->
          let (last, to_ms) =
            if kfd.olen > 0 then (kfd.last_write, cfg.write_timeout_ms)
            else (kfd.last_read, cfg.read_timeout_ms)
          in
          let remain_ms =
            (last +. float_of_int to_ms /. 1000. -. now) *. 1000.
          in
          pollto := min !pollto (max 1 (int_of_float remain_ms));
          (* Active streams must be re-polled promptly even with no socket
             input: a generator yielding [Some ""] pauses pumping until the
             next [read_out], so cap the idle wait at 25 ms. *)
          if Connection.want_pump kfd.c then pollto := min !pollto 25)
        conns;
      let n_conns = Hashtbl.length conns in
      let poll_fds = Array.make (n_conns + 1) listen_fd in
      let poll_ev = Array.make (n_conns + 1) 0 in
      poll_ev.(0) <- Poll.in_;
      let i = ref 1 in
      Hashtbl.iter
        (fun fd kfd ->
          poll_fds.(!i) <- fd;
          poll_ev.(!i) <-
            Poll.in_ lor (if kfd.olen > 0 then Poll.out else 0);
          incr i)
        conns;
      let _ready = c_poll poll_fds poll_ev !pollto in
      if poll_ev.(0) land Poll.in_ <> 0 then
        accept_all listen_fd cfg app conns;
      for j = 1 to n_conns do
        let rev = poll_ev.(j) in
        (match Hashtbl.find_opt conns poll_fds.(j) with
         | None -> ()
         | Some kfd ->
           let want_pump = Connection.want_pump kfd.c in
           if rev <> 0 || want_pump then begin
             let hup =
               rev land (Poll.err lor Poll.nval lor Poll.hup) <> 0
             in
             let alive =
               (if rev land Poll.in_ <> 0 then service_read kfd else true)
               && (if (rev land Poll.out <> 0) || want_pump then drain_conn kfd
                   else true)
             in
             if (hup && rev land Poll.in_ = 0) || not alive
                || Connection.state kfd.c = Connection.Closed
             then close_conn conns kfd
           end)
      done;
      (* deadline sweep: close connections past their read/write timeout *)
      let now2 = Unix.gettimeofday () in
      let expired = ref [] in
      Hashtbl.iter
        (fun fd kfd ->
          let (last, to_ms) =
            if kfd.olen > 0 then (kfd.last_write, cfg.write_timeout_ms)
            else if Connection.want_pump kfd.c then (kfd.last_write, max_int)
            else (kfd.last_read, cfg.read_timeout_ms)
          in
          if now2 -. last > float_of_int to_ms /. 1000. then
            expired := fd :: !expired)
        conns;
      List.iter
        (fun fd ->
          match Hashtbl.find_opt conns fd with
          | Some kfd -> close_conn conns kfd
          | None -> ())
        !expired
    end
  done;
  (try Unix.close listen_fd with _ -> ());
  let remaining = Hashtbl.fold (fun _ k acc -> k :: acc) conns [] in
  List.iter (fun kfd -> close_conn conns kfd) remaining

let spawn_workers n f =
  assert (n > 0);
  let domains =
    List.init n (fun _ ->
        (Domain.spawn[@alert "-unsafe_multidomain-do_not_spawn_domains"]) f)
  in
  Array.of_list (List.map Domain.join domains)

let serve ?(shutdown = fun () -> false) config app =
  match validate config with
  | Error msg -> Error (Ax_types.Error.Internal { message = msg })
  | Ok cfg ->
    (match cfg.tls with
     | Some _ -> Error (Ax_types.Error.Internal { message = "tls not implemented in phase 1" })
     | None ->
       match open_listeners cfg.host cfg.port cfg.workers with
       | Error _ as e -> e
       | Ok fds ->
         let domains =
           List.map
             (fun fd ->
               (Domain.spawn[@alert "-unsafe_multidomain-do_not_spawn_domains"])
                 (fun () -> worker_loop fd cfg app shutdown))
             fds
         in
         List.iter Domain.join domains;
         Ok ())
