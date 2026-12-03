type conn =
  { tr : Ax_types.Response.upgrade_transport
  ; decoder : Decoder.t
  ; events : Types.event Queue.t
  ; scratch : bytes
  ; mutable eof : bool
  ; mutable closing : bool
  ; mutable peer_done : bool
  }

let of_transport ?limits tr =
  { tr
  ; decoder = Decoder.create ?limits ~require_mask:true ()
  ; events = Queue.create ()
  ; scratch = Bytes.create 16384
  ; eof = false
  ; closing = false
  ; peer_done = false
  }
;;

let reply c s =
  try c.tr.write s with
  | _ -> ()
;;

let send_frame c s =
  if c.closing || c.peer_done
  then Error "connection closed"
  else (
    try
      c.tr.write s;
      Ok ()
    with
    | e -> Error (Printexc.to_string e))
;;

let send_text payload c = send_frame c (Frame.encode_text payload)
let send_binary payload c = send_frame c (Frame.encode_binary payload)
let ping ?payload c = send_frame c (Frame.encode_ping ?payload ())

let close ?code ?reason c =
  if not c.closing
  then (
    c.closing <- true;
    reply c (Frame.encode_close ?code ?reason ()))
;;

(* Drains the transport into the decoder once; queues decoded events.
   read contract: >0 bytes, 0 = EOF, -1 = graceful shutdown requested. *)
let fill c =
  match c.tr.read c.scratch 0 (Bytes.length c.scratch) with
  | n when n > 0 ->
    (match Decoder.feed c.decoder c.scratch ~off:0 ~len:n with
     | Ok evs -> List.iter (fun e -> Queue.add e c.events) evs
     | Error (code, reason) ->
       reply c (Frame.encode_close ~code ~reason ());
       c.peer_done <- true)
  | 0 -> c.eof <- true
  | -1 ->
    reply c (Frame.encode_close ~code:Types.Going_away ());
    c.peer_done <- true;
    c.eof <- true
  | _ -> c.eof <- true
;;

let rec recv c =
  if c.closing || c.peer_done
  then None
  else if Queue.is_empty c.events
  then
    if c.eof
    then None
    else (
      fill c;
      recv c)
  else (
    let ev = Queue.pop c.events in
    match ev with
    | Types.Ping p ->
      reply c (Frame.encode_pong ~payload:p ());
      Some ev
    | Types.Close x ->
      (match x with
       | Some (code, reason) -> reply c (Frame.encode_close ~code ~reason ())
       | None -> reply c (Frame.encode_close ()));
      c.peer_done <- true;
      Some ev
    | _ -> Some ev)
;;
