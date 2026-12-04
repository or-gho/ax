(* Per-worker WebSocket/upgrade reactor: multiplexes upgraded connections
   on the worker's [Poller] instead of spawning one Domain per socket.

   Handler compatibility: [Ax_types.Response.with_upgrade] handlers have
   type [upgrade_transport -> unit] and are written against blocking
   semantics ([read] blocks for bytes). The reactor preserves that contract
   with OCaml 5 effect handlers: [transport.read] performs [Ws_read], which
   suspends ONLY that connection's computation; the worker's event loop
   resumes the captured continuation when the fd is readable. Writes are
   appended to a per-connection queue flushed under POLLOUT interest, so a
   slow peer can never stall sibling connections on the same domain.

   Liveness: on a ~20 ms cadence the reactor sweeps entries — idle
   connections get a WebSocket Ping frame; a connection that received no
   bytes within [pong_timeout] of its last Ping is evicted through the
   suspended read's graceful-shutdown ([-1]) signal. *)

open Ax_types

(* Performed by upgrade transports when the handler blocks on socket read.
   The payload describes where decoded bytes must land; the reactor performs
   the non-blocking [Unix.read] itself and resumes with the byte count
   (>0 data, 0 EOF, -1 graceful shutdown request). *)
type read_req =
  { buf : bytes
  ; off : int
  ; len : int
  }

type _ Effect.t += Ws_read : read_req -> int Effect.t

type out_chunk =
  { s : string
  ; mutable off : int
  ; mutable len : int
  }

type entry =
  { fd : Unix.file_descr
  ; release : unit -> unit
  ; mutable pending : ((int, unit) Effect.Shallow.continuation * read_req) option
  ; leftover : bytes
  ; mutable l_off : int
  ; mutable l_len : int
  ; outq : out_chunk Queue.t
  ; mutable out_len : int
  ; mutable reg_rd : bool
  ; mutable reg_wr : bool
  ; mutable last_rx : float
  ; mutable awaiting_pong : bool
  ; mutable ping_sent : float
  ; mutable evict : bool
  ; mutable evict_at : float
  ; mutable closing : bool
  ; mutable finished : bool
  ; mutable closed : bool
  }

type status =
  | Suspended
  | Finished
  | Crashed of exn

type t =
  { poller : Poller.t
  ; ping_interval : float
  ; pong_timeout : float
  ; max_outq : int
  ; conns : (int, entry) Hashtbl.t
  ; mutable sweep_at : float
  ; mutable next_dl : float
  ; mutable shutdown : bool
  }

let create poller ~ping_interval_ms ~pong_timeout_ms ~max_outq_bytes =
  { poller
  ; ping_interval = float_of_int ping_interval_ms /. 1000.
  ; pong_timeout = float_of_int pong_timeout_ms /. 1000.
  ; max_outq = max_outq_bytes
  ; conns = Hashtbl.create 256
  ; sweep_at = 0.0
  ; next_dl = infinity
  ; shutdown = false
  }
;;

let descr fd = Poller.descr_of_fd fd

(* Keeps the Poller mask in sync with entry state: read interest only
   while a continuation is suspended on [Ws_read], write interest only
   while the output queue is non-empty (level-triggered readiness would
   otherwise spin on a writable socket). *)
let sync_mask r e =
  let rd = e.pending <> None && (not e.finished) && not e.evict in
  let wr = not (Queue.is_empty e.outq) in
  if rd <> e.reg_rd || wr <> e.reg_wr
  then (
    Poller.modify r.poller e.fd ~id:(descr e.fd) ~read:rd ~write:wr;
    e.reg_rd <- rd;
    e.reg_wr <- wr)
;;

let mk_handler e =
  { Effect.Shallow.retc = (fun () -> Finished)
  ; exnc = (fun exn -> Crashed exn)
  ; effc =
      (fun (type c) (eff : c Effect.t) ->
        match eff with
        | Ws_read req ->
          Some
            (fun (k : (c, unit) Effect.Shallow.continuation) ->
              e.pending <- Some (k, req);
              Suspended)
        | _ -> None)
  }
;;

let mark_evict e =
  if not e.evict
  then (
    e.evict <- true;
    e.evict_at <- Unix.gettimeofday ())
;;

let rec drive r e k v =
  match Effect.Shallow.continue_with k v (mk_handler e) with
  | Suspended -> sync_mask r e
  | Finished ->
    e.finished <- true;
    sync_mask r e
  | Crashed _ ->
    e.finished <- true;
    mark_evict e;
    sync_mask r e
;;

(* Bytes already buffered by the HTTP parser (e.g. a pipelined first
   frame) are served before touching the socket. *)
let[@alert "-unsafe_effects"] tr_read e buf off len =
  let avail = e.l_len - e.l_off in
  if avail > 0
  then (
    let n = min len avail in
    Bytes.blit e.leftover e.l_off buf off n;
    e.l_off <- e.l_off + n;
    n)
  else Effect.perform (Ws_read { buf; off; len })
;;

let tr_write r e s =
  let n = String.length s in
  if n > 0
  then
    if e.out_len + n > r.max_outq
    then raise (Failure "upgrade write queue overflow")
    else (
      Queue.add { s; off = 0; len = n } e.outq;
      e.out_len <- e.out_len + n;
      sync_mask r e)
;;

let tr_close e () = e.closing <- true

(* Non-blocking socket ops that retry [EINTR] instead of treating a
   delivered signal as a dead peer. *)
let rec read_fd fd buf off len =
  try Ok (Unix.read fd buf off len) with
  | Unix.Unix_error (Unix.EINTR, _, _) -> read_fd fd buf off len
  | Unix.Unix_error (Unix.EAGAIN, _, _) | Unix.Unix_error (Unix.EWOULDBLOCK, _, _) ->
    Error `Again
  | _ -> Error `Dead
;;

let rec write_fd fd s off len =
  try Ok (Unix.write fd (Bytes.unsafe_of_string s) off len) with
  | Unix.Unix_error (Unix.EINTR, _, _) -> write_fd fd s off len
  | Unix.Unix_error (Unix.EAGAIN, _, _) | Unix.Unix_error (Unix.EWOULDBLOCK, _, _) ->
    Error `Again
  | _ -> Error `Dead
;;

let evict r e =
  if not e.evict
  then (
    e.evict <- true;
    e.evict_at <- Unix.gettimeofday ();
    (match e.pending with
     | Some (k, _) ->
       e.pending <- None;
       ignore (drive r e k (-1))
     | None -> ());
    (* A handler that re-suspends after the shutdown signal is cut off:
       its continuation is dropped and the entry finalized. *)
    if e.pending <> None
    then (
      e.pending <- None;
      e.finished <- true);
    sync_mask r e)
;;

(* Dead socket: queued bytes can never be delivered — evict so the
   handler runs its close path, then drop the queue so [maybe_finalize]
   retires the fd immediately instead of waiting out a drain deadline. *)
let dead r e =
  evict r e;
  Queue.clear e.outq;
  e.out_len <- 0
;;

(* Drains the output queue with non-blocking writes; on a dead socket the
   entry is evicted and its queue dropped. Stops silently on EAGAIN. *)
let flush_out r e =
  let rec loop () =
    if not (Queue.is_empty e.outq)
    then (
      let h = Queue.peek e.outq in
      match write_fd e.fd h.s h.off h.len with
      | Error `Dead -> dead r e
      | Error `Again -> ()
      | Ok 0 -> dead r e
      | Ok n ->
        h.off <- h.off + n;
        h.len <- h.len - n;
        e.out_len <- e.out_len - n;
        if h.len = 0 then ignore (Queue.pop e.outq);
        loop ())
  in
  loop ();
  sync_mask r e
;;

let close_entry r e =
  if not e.closed
  then (
    e.closed <- true;
    e.pending <- None;
    Poller.remove r.poller e.fd;
    (try Unix.close e.fd with
     | _ -> ());
    e.release ();
    Hashtbl.remove r.conns (descr e.fd))
;;

(* Finalizes once the handler is done (or evicted/closing) AND the output
   queue has drained — the peer's close handshake is flushed before the
   fd is closed. Evicted entries that cannot drain are hard-closed by the
   sweep after [pong_timeout]. *)
let maybe_finalize r e =
  if (e.finished || e.closing || e.evict) && e.pending = None
  then
    if Queue.is_empty e.outq
    then close_entry r e
    else (
      (* Bound the output drain: a peer that never reads must not pin
         the entry — [sweep] hard-closes evicted entries once
         [pong_timeout] elapses. *)
      mark_evict e;
      sync_mask r e)
;;

(* Delivers the graceful-shutdown signal to one entry: suspended reads
   resume with [-1] (the transport's orderly-stop code), continuations
   that re-suspend are dropped, and queued output keeps flushing under
   POLLOUT interest until [maybe_finalize] retires the entry. *)
let signal_entry r e =
  e.closing <- true;
  (match e.pending with
   | Some (k, _) ->
     e.pending <- None;
     ignore (drive r e k (-1))
   | None -> ());
  (* A handler that re-suspends after the shutdown signal is cut
     off: its continuation is dropped and the entry finalized. *)
  if e.pending <> None
  then (
    e.pending <- None;
    e.finished <- true);
  flush_out r e;
  maybe_finalize r e
;;

(* Resumes a suspended read after socket readiness. *)
let service_read r e =
  match e.pending with
  | None -> ()
  | Some (k, req) ->
    if e.evict
    then (
      e.pending <- None;
      e.finished <- true)
    else (
      match read_fd e.fd req.buf req.off req.len with
      | Error `Again -> ()
      | Error `Dead -> dead r e
      | Ok 0 ->
        e.pending <- None;
        ignore (drive r e k 0)
      | Ok n ->
        e.last_rx <- Unix.gettimeofday ();
        e.awaiting_pong <- false;
        e.pending <- None;
        ignore (drive r e k n))
;;

let service r id flags =
  match Hashtbl.find_opt r.conns id with
  | None -> ()
  | Some e ->
    let hup = flags land (Poller.flag_error lor Poller.flag_hup) <> 0 in
    if flags land Poller.flag_read <> 0 then service_read r e;
    if flags land Poller.flag_write <> 0 || not (Queue.is_empty e.outq) then flush_out r e;
    if hup then evict r e;
    sync_mask r e;
    maybe_finalize r e
;;

(* Registers an upgraded fd and starts its handler computation. The fd
   stays registered on the worker's [Poller] (re-keyed masks only); the
   HTTP [Connection] has already been closed by the caller. *)
let register r ~fd ~leftover fn ~release =
  let now = Unix.gettimeofday () in
  let e =
    { fd
    ; release
    ; pending = None
    ; leftover
    ; l_off = 0
    ; l_len = Bytes.length leftover
    ; outq = Queue.create ()
    ; out_len = 0
    ; reg_rd = false
    ; reg_wr = false
    ; last_rx = now
    ; awaiting_pong = false
    ; ping_sent = 0.0
    ; evict = false
    ; evict_at = 0.0
    ; closing = r.shutdown
    ; finished = false
    ; closed = false
    }
  in
  let tr =
    { Response.read = (fun buf off len -> tr_read e buf off len)
    ; write = (fun s -> tr_write r e s)
    ; close = tr_close e
    }
  in
  Hashtbl.replace r.conns (descr fd) e;
  Poller.modify r.poller fd ~id:(descr fd) ~read:false ~write:false;
  let k0 = Effect.Shallow.fiber (fun () -> fn tr) in
  (match Effect.Shallow.continue_with k0 () (mk_handler e) with
   | Suspended -> ()
   | Finished -> e.finished <- true
   | Crashed _ ->
     e.finished <- true;
     mark_evict e);
  sync_mask r e;
  (* Upgrades completing after [begin_close] still get the orderly
     [-1] / 1001 signal instead of lingering until the drain deadline. *)
  if e.closing then signal_entry r e else maybe_finalize r e
;;

let length r = Hashtbl.length r.conns

(* Milliseconds until the soonest heartbeat deadline, or [max_int].
   Heartbeat work itself happens in [sweep]; this is a pure peek so the
   event loop can bound [Poller.wait] before blocking. *)
let time_to_next r now =
  if r.next_dl = infinity
  then max_int
  else max 1 (int_of_float ((r.next_dl -. now) *. 1000.))
;;

(* Heartbeat + eviction sweep on a ~20 ms cadence: idle entries get a
   Ping frame; entries with no inbound bytes within [pong_timeout] of the
   Ping are evicted. Recomputes [next_dl] (absolute unix time). *)
let sweep r now =
  if now -. r.sweep_at >= 0.02
  then (
    r.sweep_at <- now;
    let dl = ref infinity in
    let evicting = ref [] in
    let hard = ref [] in
    (* One shared Ping frame per sweep: identical bytes for every idle
       entry, so encode once instead of per connection. *)
    let ping = Ax_ws.Frame.encode_ping () in
    let ping_len = String.length ping in
    Hashtbl.iter
      (fun _ e ->
         if e.evict && not e.closed
         then
           if now -. e.evict_at > r.pong_timeout
           then hard := e :: !hard
           else dl := min !dl (e.evict_at +. r.pong_timeout)
         else if (not e.finished) && not e.closed
         then
           if e.awaiting_pong
           then (
             let deadline = e.ping_sent +. r.pong_timeout in
             dl := min !dl deadline;
             if now >= deadline then evicting := e :: !evicting)
           else if r.ping_interval > 0.0
           then (
             let due = e.last_rx +. r.ping_interval in
             dl := min !dl due;
             if now >= due
             then
               if not e.closing
               then (
                 if e.out_len + ping_len <= r.max_outq
                 then (
                   Queue.add { s = ping; off = 0; len = ping_len } e.outq;
                   e.out_len <- e.out_len + ping_len;
                   e.awaiting_pong <- true;
                   e.ping_sent <- now;
                   sync_mask r e)
                 else (
                   e.awaiting_pong <- true;
                   e.ping_sent <- now))
               else (
                 e.awaiting_pong <- true;
                 e.ping_sent <- now)))
      r.conns;
    List.iter (evict r) !evicting;
    List.iter (maybe_finalize r) !evicting;
    List.iter (close_entry r) !hard;
    r.next_dl <- !dl)
;;

(* Graceful shutdown signal for every live entry. [r.shutdown] is set
   first so connections upgraded mid-drain ([register]) inherit the
   signal immediately. Entries are snapshotted before iteration:
   [signal_entry] can retire entries via [close_entry], which mutates
   [r.conns]. *)
let begin_close r =
  r.shutdown <- true;
  let entries = Hashtbl.fold (fun _ e acc -> e :: acc) r.conns [] in
  List.iter (signal_entry r) entries
;;

(* Graceful shutdown: suspended reads are resumed with [-1] so handlers run
   their close path, queued output gets one best-effort non-blocking
   flush, then every fd is closed and its gate slot released. *)
let close_all r =
  let entries = Hashtbl.fold (fun _ e acc -> e :: acc) r.conns [] in
  List.iter
    (fun e ->
       (match e.pending with
        | Some (k, _) ->
          e.pending <- None;
          ignore (drive r e k (-1))
        | None -> ());
       e.pending <- None;
       (* Best-effort flush so close handshakes written during the [-1]
          resume still reach the peer before the fd closes. *)
       flush_out r e;
       Poller.remove r.poller e.fd;
       (try Unix.close e.fd with
        | _ -> ());
       e.release ();
       e.closed <- true)
    entries;
  Hashtbl.reset r.conns
;;
