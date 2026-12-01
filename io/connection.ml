type state =
  | Reading_head
  | Reading_body
  | Handling
  | Writing
  | Streaming
  | Keep_alive
  | Closing
  | Closed

type stream = {
  pull : unit -> string option;
  mode : [ `Chunked | `Close_delimited ];
  pending : string Queue.t;
  mutable yields : int;
}

type t = {
  app : Ax_core.App.t;
  limits : Ax_http1.Limits.t;
  mutable parser : Ax_http1.Request_parser.t;
  inbuf : Buffers.t;
  outbuf : Buffers.t;
  scratch : bytes;
  mutable st : state;
  mutable closing : bool;
  mutable first_error : Ax_types.Error.t option;
  mutable stream : stream option;
}

let scratch_size = 16384

(* Bounded backpressure: pumping stops once the output buffer passes the
   high-water mark; every emitted frame is <= [piece_max] bytes, and below
   the mark at least [capacity - high_water] (> piece_max) bytes are
   writable, so each [write_all] below is always a full write. *)
let stream_high_water = 192 * 1024
let piece_max = 32 * 1024
let max_yields = 1024

let create ?limits app =
  let lim = match limits with Some l -> l | None -> Ax_http1.Limits.default in
  {
    app;
    limits = lim;
    parser = Ax_http1.Request_parser.create ~limits:lim ();
    inbuf = Buffers.create 65536;
    outbuf = Buffers.create 262144;
    scratch = Bytes.create scratch_size;
    st = Reading_head;
    closing = false;
    first_error = None;
    stream = None;
  }

let state c = c.st
let error c = c.first_error

let in_flight c =
  match c.st with
  | Reading_body | Handling | Writing | Streaming -> true
  | Reading_head | Keep_alive | Closing | Closed -> false
;;

let readable c = Buffers.length c.outbuf
let want_pump c = c.stream <> None

let conn_tokens req =
  match
    Ax_types.Headers.get (Ax_types.Request.headers req) "connection"
  with
  | None -> []
  | Some v ->
    String.split_on_char ',' v
    |> List.map (fun s ->
           let s = String.trim s in
           String.lowercase_ascii s)

let keep_alive req =
  let toks = conn_tokens req in
  match Ax_types.Request.version req with
  | Ax_types.Version.Http11 -> not (List.mem "close" toks)
  | Ax_types.Version.Http10 -> List.mem "keep-alive" toks

let write_all c s =
  let b = Bytes.of_string s in
  let n = Buffers.write c.outbuf b ~off:0 ~len:(Bytes.length b) in
  assert (n = Bytes.length b)

let serialize_into_out c resp =
  (* Fast path: emit straight into the 16 KiB scratch slice — no intermediate
     [Bytes.create]. On [Error] the body was NOT consumed (serialize_into
     takes it only after a successful emit), so the exact-size [serialize]
     fallback still works for oversized responses. *)
  match
    Ax_http1.Response_serializer.serialize_into resp ~buf:c.scratch ~off:0
      ~len:scratch_size
  with
  | Ok n -> ignore (Buffers.write c.outbuf c.scratch ~off:0 ~len:n)
  | Error _ ->
    match Ax_http1.Response_serializer.serialize resp with
    | Ok bytes ->
      ignore (Buffers.write c.outbuf bytes ~off:0 ~len:(Bytes.length bytes))
    | Error e ->
      if c.first_error = None then c.first_error <- Some e;
      c.closing <- true

(* Splits [payload] into <= [piece_max] frames: [encode_chunk]-framed for
   [`Chunked], raw slices for [`Close_delimited]. *)
let enqueue_payload s payload =
  let len = String.length payload in
  let rec go off =
    if off < len then begin
      let n = min piece_max (len - off) in
      let piece = String.sub payload off n in
      let frame =
        match s.mode with
        | `Chunked -> Ax_http1.Response_serializer.encode_chunk piece
        | `Close_delimited -> piece
      in
      Queue.add frame s.pending;
      go (off + n)
    end
  in
  go 0

let stream_fail c s e =
  (* A raising generator truncates the stream: no [final_chunk], so clients
     see an aborted body instead of a false clean EOF. *)
  if c.first_error = None then
    c.first_error <-
      Some
        (Ax_types.Error.Internal
           { message = "stream body raised: " ^ Printexc.to_string e });
  c.stream <- None;
  c.closing <- true;
  c.st <- Closing

let finish_stream c s =
  (match s.mode with
   | `Chunked -> write_all c Ax_http1.Response_serializer.final_chunk
   | `Close_delimited -> c.closing <- true);
  c.stream <- None;
  c.st <- Writing

let next_frame c s =
  if not (Queue.is_empty s.pending) then `Data (Queue.pop s.pending)
  else
    match (try Ok (s.pull ()) with e -> Error e) with
    | Error e -> `Fail e
    | Ok None -> `Eof
    | Ok (Some "") ->
      s.yields <- s.yields + 1;
      if s.yields >= max_yields then begin
        s.yields <- 0;
        `Blocked
      end
      else `Retry
    | Ok (Some payload) ->
      s.yields <- 0;
      enqueue_payload s payload;
      `Retry

let pump_stream c =
  match c.stream with
  | None -> ()
  | Some s ->
    let rec loop () =
      if Buffers.length c.outbuf >= stream_high_water then ()
      else
        match next_frame c s with
        | `Data bytes -> write_all c bytes; loop ()
        | `Retry -> loop ()
        | `Blocked -> ()
        | `Eof -> finish_stream c s
        | `Fail e -> stream_fail c s e
    in
    loop ()

let dispatch c req =
  c.st <- Handling;
  c.closing <- not (keep_alive req);
  let resp = Ax_core.App.handle c.app req in
  let body = Ax_types.Response.body resp in
  let code = Ax_types.Status.code (Ax_types.Response.status resp) in
  let no_body_status =
    (code >= 100 && code < 200) || code = 204 || code = 304
  in
  if Ax_types.Body.is_stream body && not no_body_status then begin
    let head, mode = Ax_http1.Response_serializer.serialize_stream_headers resp in
    write_all c head;
    (match Ax_types.Body.take_stream body with
     | Ok pull ->
       c.stream <-
         Some { pull; mode; pending = Queue.create (); yields = 0 };
       Ax_http1.Request_parser.reset c.parser;
       c.st <- Streaming;
       pump_stream c
     | Error _ ->
       (* Defensive: [is_stream] passed but [take_stream] refused. *)
       if c.first_error = None then
         c.first_error <-
           Some
             (Ax_types.Error.Internal { message = "stream body unavailable" });
       c.closing <- true;
       c.st <- Closing)
  end else if Ax_types.Body.is_stream body then begin
    (* 1xx/204/304 forbid a body: headers only, stream discarded. *)
    let head, _ = Ax_http1.Response_serializer.serialize_stream_headers resp in
    write_all c head;
    ignore (Ax_types.Body.take_stream body);
    Ax_http1.Request_parser.reset c.parser;
    c.st <- Writing
  end else begin
    serialize_into_out c resp;
    Ax_http1.Request_parser.reset c.parser;
    c.st <- Writing
  end

let fail_with c e =
  if c.first_error = None then c.first_error <- Some e;
  let resp = Ax_core.Error_handling.of_error e in
  serialize_into_out c resp;
  c.closing <- true;
  c.st <- Closing

let rec pump_loop c =
  match c.st with
  | Reading_head | Reading_body ->
    if Buffers.length c.inbuf = 0 then ()
    else begin
      let n = Buffers.read c.inbuf c.scratch ~off:0 ~len:scratch_size in
      let res, consumed =
        Ax_http1.Request_parser.feed c.parser ~buf:c.scratch ~off:0 ~len:n
      in
      Buffers.consume c.inbuf consumed;
      match res with
      | Ax_http1.Request_parser.Need_more_bytes p ->
        c.parser <- p;
        if consumed > 0 && Buffers.length c.inbuf > 0 then pump_loop c
      | Ax_http1.Request_parser.Request (req, p) ->
        c.parser <- p;
        c.st <- Reading_head;
        dispatch c req;
        if c.st <> Writing then pump_loop c
      | Ax_http1.Request_parser.Error e -> fail_with c e
    end
  | Keep_alive ->
    c.st <- Reading_head;
    pump_loop c
  | _ -> ()

let pump c = pump_loop c

let feed c buf ~off ~len =
  assert (off >= 0);
  assert (len >= 0);
  assert (off + len <= Bytes.length buf);
  match c.st with
  | Closed | Closing -> ()
  | _ ->
    if c.st = Keep_alive then c.st <- Reading_head;
    let written = Buffers.write c.inbuf buf ~off ~len in
    if written < len then begin
      (* inbuf is bounded; never drop bytes silently — fail the connection *)
      if c.first_error = None then
        c.first_error <- Some (Ax_types.Error.Internal { message = "receive buffer overflow" });
      c.closing <- true;
      c.st <- Closing
    end
    else if c.st = Reading_head || c.st = Reading_body then pump c

let finish_drain c =
  match c.st with
  | Writing ->
    c.st <- (if c.closing then Closed else Keep_alive);
    if c.st = Keep_alive then pump c
  | Closing -> c.st <- Closed
  | _ -> ()

let read_out c buf ~off ~len =
  assert (off >= 0);
  assert (len >= 0);
  assert (off + len <= Bytes.length buf);
  let n = Buffers.read c.outbuf buf ~off ~len in
  Buffers.consume c.outbuf n;
  if Buffers.length c.outbuf = 0 then begin
    (match c.st with
     | Streaming -> pump_stream c
     | _ -> ());
    if Buffers.length c.outbuf = 0 then finish_drain c
  end;
  n

let close c =
  c.st <- Closed;
  c.stream <- None;
  Buffers.clear c.inbuf;
  Buffers.clear c.outbuf
