type state =
  | Reading_head
  | Reading_body
  | Handling
  | Writing
  | Streaming
  | Keep_alive
  | Closing
  | Upgraded
  | Closed

type stream =
  { pull : unit -> (string option, string) result
  ; mode : [ `Chunked | `Close_delimited ]
  ; pending : string Queue.t
  ; mutable yields : int
  }

(* Pending output slices are stored as parallel arrays — a window into an
   immutable [bytes] block. String payloads enter via
   [Bytes.unsafe_of_string]: the bytes are only ever read
   (blit/writev), never written through. Parallel arrays keep enqueue and
   the vectored view allocation-free. *)
type ring =
  { mutable d : bytes array
  ; mutable o : int array
  ; mutable l : int array
  ; mutable head : int
  ; mutable cnt : int
  }

let ring_create cap =
  { d = Array.make cap Bytes.empty
  ; o = Array.make cap 0
  ; l = Array.make cap 0
  ; head = 0
  ; cnt = 0
  }
;;

let ring_grow r =
  let ncap = Array.length r.d * 2 in
  let nd = Array.make ncap Bytes.empty in
  let no = Array.make ncap 0 in
  let nl = Array.make ncap 0 in
  for i = 0 to r.cnt - 1 do
    let j = (r.head + i) mod Array.length r.d in
    nd.(i) <- r.d.(j);
    no.(i) <- r.o.(j);
    nl.(i) <- r.l.(j)
  done;
  r.d <- nd;
  r.o <- no;
  r.l <- nl;
  r.head <- 0
;;

let ring_push r data off len =
  if r.cnt = Array.length r.d then ring_grow r;
  let i = (r.head + r.cnt) mod Array.length r.d in
  r.d.(i) <- data;
  r.o.(i) <- off;
  r.l.(i) <- len;
  r.cnt <- r.cnt + 1
;;

let ring_idx r i = (r.head + i) mod Array.length r.d

let ring_pop r =
  r.head <- (r.head + 1) mod Array.length r.d;
  r.cnt <- r.cnt - 1
;;

(* Reusable flat arrays the vectored socket writer consumes: filled by
   [pending_writev], passed to [Writev.writev_arrays]. Fixed size per
   connection — no per-flush allocation. *)
type writev_view =
  { wv_d : bytes array
  ; wv_o : int array
  ; wv_l : int array
  }

let writev_cap = 64

type upgrade_gate =
  { acquire : unit -> bool
  ; release : unit -> unit
  }

(* Result of the socket-refill callback used by pull-based request body
   streaming: [Ok] means fresh bytes were appended to [inbuf], [Eof] is a
   clean peer close, [Timeout] the read deadline expired, [Error] a fatal
   I/O failure. *)
type body_source_result =
  [ `Ok
  | `Eof
  | `Timeout
  | `Error of string
  ]

type t =
  { app : Ax_core.App.t
  ; limits : Ax_http1.Limits.t
  ; upgrade_gate : upgrade_gate option
  ; mutable parser : Ax_http1.Request_parser.t
  ; inbuf : Buffers.t
  ; mutable out : ring
  ; wv : writev_view
  ; mutable out_len : int
  ; scratch : bytes
  ; mutable st : state
  ; mutable closing : bool
  ; mutable first_error : Ax_types.Error.t option
  ; mutable stream : stream option
  ; mutable pending_upgrade : (Ax_types.Response.upgrade_transport -> unit) option
  ; mutable upgrade_held : bool
  ; slab : bytes option
  ; mutable slab_pos : int
  ; req_mode : bool
  ; mutable req_fill : (unit -> body_source_result) option
  ; mutable req_done : bool
  ; mutable req_stream : bool
  ; mutable head_scan : int
  ; mutable head_line_scan : int
  }

let scratch_size = 16384

(* Bounded backpressure: pumping stops once pending output passes the
   high-water mark; every emitted frame is <= [piece_max] bytes, and below
   the mark at least [max_pending - high_water] (> piece_max) bytes are
   accepted, so each enqueue below always fits. *)
let stream_high_water = 192 * 1024
let piece_max = 32 * 1024
let max_yields = 1024

(* Hard cap on queued output across all responses on one connection:
   prevents unbounded memory growth from pipelined requests or a fast
   generator. Exceeding it fails the connection cleanly. *)
let max_pending = 8 * 1024 * 1024

let create ?limits ?upgrade_gate ?write_slab ?(stream_bodies = false) app =
  let lim =
    match limits with
    | Some l -> l
    | None -> Ax_http1.Limits.default
  in
  (* Streaming mode buffers whole request heads in [inbuf] before the
     header-only parse, so size it for the configured header limit plus
     pipelined-body slack instead of the fixed 64 KiB. *)
  let inbuf_cap =
    if stream_bodies
    then max 65536 (lim.max_request_line_bytes + lim.max_header_bytes + 8192)
    else 65536
  in
  { app
  ; limits = lim
  ; upgrade_gate
  ; parser = Ax_http1.Request_parser.create ~limits:lim ()
  ; inbuf = Buffers.create inbuf_cap
  ; out = ring_create 16
  ; wv =
      { wv_d = Array.make writev_cap Bytes.empty
      ; wv_o = Array.make writev_cap 0
      ; wv_l = Array.make writev_cap 0
      }
  ; out_len = 0
  ; scratch = Bytes.create scratch_size
  ; st = Reading_head
  ; closing = false
  ; first_error = None
  ; stream = None
  ; pending_upgrade = None
  ; upgrade_held = false
  ; slab = write_slab
  ; slab_pos = 0
  ; req_mode = stream_bodies
  ; req_fill = None
  ; req_done = false
  ; req_stream = false
  ; head_scan = 0
  ; head_line_scan = 0
  }
;;

(* Installs the socket-refill callback used by [Body.read_chunk] pulls in
   streaming mode. The callback appends freshly-read bytes to [inbuf] and
   reports [body_source_result]; it is invoked only when the decoder has
   consumed every buffered byte. *)
let set_body_source c fill = c.req_fill <- Some fill
let state c = c.st
let error c = c.first_error

let in_flight c =
  match c.st with
  | Reading_body | Handling | Writing | Streaming | Upgraded -> true
  | Reading_head | Keep_alive | Closing | Closed -> false
;;

let readable c = c.out_len
let want_pump c = c.stream <> None
let ascii_lower c = if c >= 'A' && c <= 'Z' then Char.chr (Char.code c + 32) else c

(* Zero-alloc case-insensitive token membership for comma-separated header
   values like Connection. [want] must already be lowercase. *)
let rec skip_ows v i n =
  if i < n && (v.[i] = ' ' || v.[i] = '\t') then skip_ows v (i + 1) n else i
;;

let rec token_comma_end v i n =
  if i < n && v.[i] <> ',' then token_comma_end v (i + 1) n else i
;;

let rec trim_ows_end v s e =
  if e > s && (v.[e - 1] = ' ' || v.[e - 1] = '\t') then trim_ows_end v s (e - 1) else e
;;

let token_eq v s e want =
  let w = String.length want in
  e - s = w
  &&
  let rec go k = k >= w || (ascii_lower v.[s + k] = want.[k] && go (k + 1)) in
  go 0
;;

let ci_token_mem v want =
  let n = String.length v in
  let rec scan i =
    if i >= n
    then false
    else (
      let s = skip_ows v i n in
      let e = trim_ows_end v s (token_comma_end v s n) in
      token_eq v s e want || (e < n && scan (e + 1)))
  in
  scan 0
;;

let conn_value req = Ax_types.Headers.get (Ax_types.Request.headers req) "connection"

let keep_alive req =
  match Ax_types.Request.version req with
  | Ax_types.Version.Http11 ->
    (match conn_value req with
     | None -> true
     | Some v -> not (ci_token_mem v "close"))
  | Ax_types.Version.Http10 ->
    (match conn_value req with
     | None -> false
     | Some v -> ci_token_mem v "keep-alive")
;;

(* Enqueues [len] bytes of [data] starting at [off] as a pending slice.
   Returns [false] (and fails the connection) when the pending cap is
   exceeded; callers treat that like any other terminal error. *)
let output_error c e =
  if c.first_error = None then c.first_error <- Some e;
  c.closing <- true
;;

let enqueue_slice c data off len =
  if len <= 0
  then true
  else if c.out_len + len > max_pending
  then (
    if c.first_error = None
    then
      c.first_error
      <- Some (Ax_types.Error.Internal { message = "output buffer overflow" });
    c.closing <- true;
    c.st <- Closing;
    false)
  else (
    ring_push c.out data off len;
    c.out_len <- c.out_len + len;
    true)
;;

let enqueue_string c s = enqueue_slice c (Bytes.unsafe_of_string s) 0 (String.length s)

let output_overflow c =
  if c.first_error = None
  then
    c.first_error <- Some (Ax_types.Error.Internal { message = "output buffer overflow" });
  c.closing <- true
;;

(* Case-insensitive ASCII prefix match of lowercase literal [s] against
   [bytes[i..i+len)]; false when out of range. Top-level recursion keeps
   the serialized-head scan allocation-free. *)
let rec ci_go bytes i s k n =
  k >= n || (ascii_lower (Bytes.get bytes (i + k)) = s.[k] && ci_go bytes i s (k + 1) n)
;;

let ci_prefix bytes i s =
  let n = String.length s in
  i + n <= Bytes.length bytes && ci_go bytes i s 0 n
;;

(* Zero-alloc scan of the serialized head for a "Date:" header line
   (case-insensitive, anchored at a line start) within [lo, hi).
   Equivalent to [Headers.mem headers "date"] but avoids per-field
   lowercase copies. *)
let rec head_scan bytes h i ls =
  if i >= h
  then false
  else if ls && i + 5 <= h && ci_prefix bytes i "date:"
  then true
  else head_scan bytes h (i + 1) (Bytes.get bytes i = '\n')
;;

let head_has_date bytes lo hi = head_scan bytes hi lo true

(* Locates the "\r\n\r\n" head terminator within [lo, hi); -1 when absent.
   Tail-recursive, allocation-free; returns the absolute index of the
   first '\\r'. *)
let rec find_head_go bytes hi i =
  if i + 3 >= hi
  then -1
  else if
    Bytes.get bytes i = '\r'
    && Bytes.get bytes (i + 1) = '\n'
    && Bytes.get bytes (i + 2) = '\r'
    && Bytes.get bytes (i + 3) = '\n'
  then i
  else find_head_go bytes hi (i + 1)
;;

let find_head_end bytes lo hi = find_head_go bytes hi lo

(* Enqueues the serialized response occupying [buf[base..base+total)) as
   zero-copy pending slices, splicing the cached [Date:] line when the
   response does not already carry one. [buf] may be a per-connection
   serialization result or a slice of the shared worker write slab. *)
let enqueue_serialized_region c resp buf base total =
  let h = find_head_end buf base (base + total) in
  if h < 0
  then (
    (* Defensive: serializer contract guarantees the terminator. *)
    if c.first_error = None
    then
      c.first_error
      <- Some (Ax_types.Error.Internal { message = "malformed serialized response" });
    c.closing <- true)
  else if
    head_has_date buf base h || Ax_types.Response.version resp <> Ax_types.Version.Http11
  then ignore (enqueue_slice c buf base total)
  else (
    (* head[base..h+2) keeps the first CRLF of the terminator; the cached
       "Date: ...\r\n\r\n" suffix completes the head; body follows. *)
    let date = Date_cache.current_header_suffix () in
    let date_b = Bytes.unsafe_of_string date in
    ignore (enqueue_slice c buf base (h + 2 - base));
    ignore (enqueue_slice c date_b 0 (String.length date));
    ignore (enqueue_slice c buf (h + 4) (base + total - h - 4)))
;;

(* Fresh-allocation path: [serialize] produces a private [Bytes.t] per
   response — used when no slab is configured, when a response exceeds
   the slab's remaining capacity, or as the streaming/error fallback. *)
let enqueue_serialized_fresh c resp =
  match Ax_http1.Response_serializer.serialize resp with
  | Error e -> output_error c e
  | Ok bytes ->
    let total = Bytes.length bytes in
    if c.out_len + total > max_pending
    then output_overflow c
    else enqueue_serialized_region c resp bytes 0 total
;;

(* Serializes [resp] into the pending queue. With [~write_slab] the
   response is packed at the connection's advancing slab offset so a
   pipelined batch shares one worker-owned buffer; an undersized tail
   falls back to [serialize] without touching bytes already written.
   Slab slices never outlive a drain: [release_slab] privatizes any
   unsent remainder before the next connection or [Poller.wait]. *)
let enqueue_serialized c resp =
  match c.slab with
  | None -> enqueue_serialized_fresh c resp
  | Some slab ->
    let pos = c.slab_pos in
    let avail = Bytes.length slab - pos in
    (match
       Ax_http1.Response_serializer.serialize_into resp ~buf:slab ~off:pos ~len:avail
     with
     | Ok n ->
       if c.out_len + n > max_pending
       then output_overflow c
       else (
         enqueue_serialized_region c resp slab pos n;
         c.slab_pos <- pos + n)
     | Error e ->
       (* [serialize_into] checks capacity BEFORE taking the body, so a
          too-small slab tail is safely retried via [serialize]; every
          other failure is terminal for this response. [serialized_size]
          only runs on this rare path to tell the two apart. *)
       if Ax_http1.Response_serializer.serialized_size resp > avail
       then enqueue_serialized_fresh c resp
       else output_error c e)
;;

(* Splits [payload] into <= [piece_max] frames: [encode_chunk]-framed for
   [`Chunked], raw slices for [`Close_delimited]. *)
let enqueue_payload c s payload =
  let len = String.length payload in
  let rec go off =
    if off < len
    then (
      let n = min piece_max (len - off) in
      let piece = String.sub payload off n in
      let frame =
        match s.mode with
        | `Chunked -> Ax_http1.Response_serializer.encode_chunk piece
        | `Close_delimited -> piece
      in
      ignore (enqueue_string c frame);
      go (off + n))
  in
  go 0
;;

let stream_fail c s e =
  (* A raising generator truncates the stream: no [final_chunk], so clients
     see an aborted body instead of a false clean EOF. *)
  if c.first_error = None
  then
    c.first_error
    <- Some
         (Ax_types.Error.Internal
            { message = "stream body raised: " ^ Printexc.to_string e });
  c.stream <- None;
  c.closing <- true;
  c.st <- Closing
;;

let finish_stream c s =
  (match s.mode with
   | `Chunked -> ignore (enqueue_string c Ax_http1.Response_serializer.final_chunk)
   | `Close_delimited -> c.closing <- true);
  c.stream <- None;
  c.st <- Writing
;;

let next_frame c s =
  if not (Queue.is_empty s.pending)
  then `Data (Queue.pop s.pending)
  else (
    match
      try `Res (s.pull ()) with
      | e -> `Exn e
    with
    | `Exn e -> `Fail e
    | `Res (Error m) -> `Fail (Failure m)
    | `Res (Ok None) -> `Eof
    | `Res (Ok (Some "")) ->
      s.yields <- s.yields + 1;
      if s.yields >= max_yields
      then (
        s.yields <- 0;
        `Blocked)
      else `Retry
    | `Res (Ok (Some payload)) ->
      s.yields <- 0;
      enqueue_payload c s payload;
      `Retry)
;;

let rec pump_stream c =
  match c.stream with
  | None -> ()
  | Some s ->
    if c.out_len >= stream_high_water
    then ()
    else (
      match next_frame c s with
      | `Data bytes ->
        ignore (enqueue_string c bytes);
        pump_stream c
      | `Retry -> pump_stream c
      | `Blocked -> ()
      | `Eof -> finish_stream c s
      | `Fail e -> stream_fail c s e)
;;

let service_unavailable () =
  match Ax_types.Status.make 503 "Service Unavailable" with
  | Some s -> Ax_types.Response.text ~status:s "too many upgraded connections"
  | None -> assert false
;;

(* Pull-based request body: drains [inbuf] through the incremental
   decoder, refilling from the socket via [req_fill] when empty. Tail
   recursion keeps chunk pulls allocation-light; [consume] always advances
   by the decoder-reported count so pipelined bytes survive body EOF. *)
let rec req_pull c dec =
  let n = Buffers.length c.inbuf in
  if n > 0
  then (
    let got =
      Buffers.read c.inbuf c.scratch ~off:0 ~len:(min n (Bytes.length c.scratch))
    in
    match Ax_http1.Request_parser.feed_body dec ~buf:c.scratch ~off:0 ~len:got with
    | `Chunk (s, consumed) ->
      Buffers.consume c.inbuf consumed;
      Ok (Some s)
    | `Need_more consumed ->
      Buffers.consume c.inbuf consumed;
      req_pull c dec
    | `Done consumed ->
      Buffers.consume c.inbuf consumed;
      c.req_done <- true;
      Ok None
    | `Too_large -> Error "Payload Too Large"
    | `Error msg -> Error msg)
  else (
    (* [inbuf] is empty: a zero-length feed lets a completed decoder
       report [`Done] without touching the socket (fixed-length bodies
       know their end; chunked still needs trailer bytes). *)
    match Ax_http1.Request_parser.feed_body dec ~buf:c.scratch ~off:0 ~len:0 with
    | `Done _ ->
      c.req_done <- true;
      Ok None
    | `Need_more _ -> req_refill c dec
    | `Too_large -> Error "Payload Too Large"
    | `Error msg -> Error msg
    | `Chunk _ -> assert false)

and req_refill c dec =
  match c.req_fill with
  | None -> Error "request body source unavailable"
  | Some fill ->
    (match fill () with
     | `Ok -> req_pull c dec
     | `Eof -> if c.req_done then Ok None else Error "unexpected end of request body"
     | `Timeout -> Error "Request body read timeout"
     | `Error msg -> Error msg)
;;

let dispatch c req =
  c.st <- Handling;
  c.closing <- not (keep_alive req);
  let resp = Ax_core.App.handle c.app req in
  (* Keep-alive airlock: a handler returning before draining a pull-based
     request body leaves unread upload bytes that would corrupt the next
     request — force [Connection: close] and shut the socket after flush. *)
  let resp =
    if c.req_stream && not c.req_done
    then (
      c.closing <- true;
      Ax_types.Response.with_header "connection" "close" resp)
    else resp
  in
  let resp =
    match Ax_types.Response.upgrade_handler resp with
    | None -> resp
    | Some fn ->
      (match c.upgrade_gate with
       | Some g when not (g.acquire ()) ->
         (* Upgrade cap reached: refuse with 503 instead of serializing 101. *)
         service_unavailable ()
       | g ->
         c.upgrade_held <- g <> None;
         c.pending_upgrade <- Some fn;
         resp)
  in
  let body = Ax_types.Response.body resp in
  let code = Ax_types.Status.code (Ax_types.Response.status resp) in
  let no_body_status = (code >= 100 && code < 200) || code = 204 || code = 304 in
  if Ax_types.Body.is_stream body && not no_body_status
  then (
    let head, mode = Ax_http1.Response_serializer.serialize_stream_headers resp in
    ignore (enqueue_string c head);
    match Ax_types.Body.take_stream body with
    | Ok pull ->
      c.stream <- Some { pull; mode; pending = Queue.create (); yields = 0 };
      c.parser <- Ax_http1.Request_parser.create ~limits:c.limits ();
      c.st <- Streaming;
      pump_stream c
    | Error _ ->
      (* Defensive: [is_stream] passed but [take_stream] refused. *)
      if c.first_error = None
      then
        c.first_error
        <- Some (Ax_types.Error.Internal { message = "stream body unavailable" });
      c.closing <- true;
      c.st <- Closing)
  else if Ax_types.Body.is_stream body
  then (
    (* 1xx/204/304 forbid a body: headers only, stream discarded. *)
    let head, _ = Ax_http1.Response_serializer.serialize_stream_headers resp in
    ignore (enqueue_string c head);
    ignore (Ax_types.Body.take_stream body);
    c.st <- Writing)
  else (
    enqueue_serialized c resp;
    c.parser <- Ax_http1.Request_parser.create ~limits:c.limits ();
    c.st <- Writing)
;;

let fail_with c e =
  if c.first_error = None then c.first_error <- Some e;
  let resp = Ax_core.Error_handling.of_error e in
  enqueue_serialized c resp;
  c.closing <- true;
  c.st <- Closing
;;

(* Streaming-mode head pump: accumulates the request head in [inbuf] and
   parses it once [parse_headers_only] sees the full header block, then
   attaches either [Body.empty] or a pull-based [Body.of_stream] decoder
   before dispatching. *)
let pump_head_stream c =
  let n = Buffers.length c.inbuf in
  let max_head = c.limits.max_request_line_bytes + c.limits.max_header_bytes + 4 in
  let rec scan_line i =
    if i >= n
    then (
      c.head_line_scan <- i;
      if n > c.limits.max_request_line_bytes + 1
      then
        fail_with
          c
          (Ax_types.Error.Malformed_request { message = "request line too long" }))
    else if Buffers.get c.inbuf i = '\n'
    then (
      c.head_line_scan <- i + 1;
      if i > c.limits.max_request_line_bytes + 1
      then
        fail_with
          c
          (Ax_types.Error.Malformed_request { message = "request line too long" }))
    else scan_line (i + 1)
  in
  if n > max_head
  then
    fail_with c (Ax_types.Error.Malformed_request { message = "request head too large" })
  else (
    if c.head_line_scan < n then scan_line c.head_line_scan;
    if c.st = Reading_head
    then (
      let rec scan_terminator i =
        if i + 3 >= n
        then c.head_scan <- max 0 (n - 3)
        else if
          Buffers.get c.inbuf i = '\r'
          && Buffers.get c.inbuf (i + 1) = '\n'
          && Buffers.get c.inbuf (i + 2) = '\r'
          && Buffers.get c.inbuf (i + 3) = '\n'
        then (
          let hb = Buffers.to_bytes c.inbuf in
          match
            Ax_http1.Request_parser.parse_headers_only
              ~limits:c.limits
              hb
              ~off:0
              ~len:(Bytes.length hb)
          with
          | `Need_more -> c.head_scan <- max 0 (n - 3)
          | `Error e -> fail_with c e
          | `Headers (req0, framing, body_off) ->
            Buffers.consume c.inbuf body_off;
            c.head_scan <- 0;
            c.head_line_scan <- 0;
            c.req_stream <- false;
            c.req_done <- false;
            let body =
              match framing with
              | Ax_http1.Request_parser.No_body | Ax_http1.Request_parser.Fixed_length 0
                -> Ax_types.Body.empty
              | fr ->
                c.req_stream <- true;
                let dec =
                  Ax_http1.Request_parser.create_body_decoder
                    ~max_bytes:c.limits.max_body_bytes
                    fr
                in
                let cl =
                  match fr with
                  | Ax_http1.Request_parser.Fixed_length n -> Some n
                  | _ -> None
                in
                Ax_types.Body.of_stream ?content_length:cl (fun () -> req_pull c dec)
            in
            let req =
              Ax_types.Request.make
                (Ax_types.Request.method_ req0)
                (Ax_types.Request.target req0)
                (Ax_types.Request.version req0)
                (Ax_types.Request.headers req0)
                body
            in
            dispatch c req)
        else scan_terminator (i + 1)
      in
      if c.st = Reading_head then scan_terminator c.head_scan))
;;

let rec pump c =
  match c.st with
  | Reading_head when c.req_mode ->
    if Buffers.length c.inbuf = 0 then () else pump_head_stream c
  | Reading_head | Reading_body ->
    if Buffers.length c.inbuf = 0
    then ()
    else (
      let n = Buffers.read c.inbuf c.scratch ~off:0 ~len:scratch_size in
      let res, consumed =
        Ax_http1.Request_parser.feed c.parser ~buf:c.scratch ~off:0 ~len:n
      in
      assert (consumed >= 0 && consumed <= n);
      Buffers.consume c.inbuf consumed;
      match res with
      | Ax_http1.Request_parser.Need_more_bytes p ->
        c.parser <- p;
        if consumed > 0 && Buffers.length c.inbuf > 0 then pump c
      | Ax_http1.Request_parser.Request (req, p) ->
        c.parser <- p;
        c.st <- Reading_head;
        dispatch c req;
        if c.st <> Writing then pump c
      | Ax_http1.Request_parser.Error e -> fail_with c e)
  | Keep_alive ->
    c.st <- Reading_head;
    pump c
  | _ -> ()
;;

let feed c buf ~off ~len =
  assert (off >= 0);
  assert (len >= 0);
  assert (off + len <= Bytes.length buf);
  match c.st with
  | Closed | Closing | Upgraded -> ()
  | _ ->
    if c.st = Keep_alive then c.st <- Reading_head;
    let written = Buffers.write c.inbuf buf ~off ~len in
    if written < len
    then (
      (* inbuf is bounded; never drop bytes silently — fail the connection *)
      if c.first_error = None
      then
        c.first_error
        <- Some (Ax_types.Error.Internal { message = "receive buffer overflow" });
      c.closing <- true;
      c.st <- Closing)
    else if c.st = Reading_head || c.st = Reading_body
    then pump c
;;

let finish_drain c =
  match c.st with
  | Writing ->
    if c.pending_upgrade <> None
    then c.st <- Upgraded
    else (
      c.st <- (if c.closing then Closed else Keep_alive);
      if c.st = Keep_alive then pump c)
  | Closing -> c.st <- Closed
  | _ -> ()
;;

(* Post-drain side effects shared by [read_out] and [out_advance]: once
   pending output empties, an active stream refills and a finished
   response advances the state machine. *)
let post_drain c =
  if c.out_len = 0
  then (
    (match c.st with
     | Streaming -> pump_stream c
     | _ -> ());
    if c.out_len = 0 then finish_drain c)
;;

(* Consumes up to [len] pending bytes into [buf[off..)], returning the
   count copied. Top-level recursion keeps the hot path allocation-free. *)
let rec copy_out c buf off len acc =
  if acc >= len || c.out.cnt = 0
  then acc
  else (
    let i = ring_idx c.out 0 in
    let n = min c.out.l.(i) (len - acc) in
    if n > 0 then Bytes.blit c.out.d.(i) c.out.o.(i) buf (off + acc) n;
    c.out.o.(i) <- c.out.o.(i) + n;
    c.out.l.(i) <- c.out.l.(i) - n;
    c.out_len <- c.out_len - n;
    if c.out.l.(i) = 0
    then (
      ignore (ring_pop c.out);
      copy_out c buf off len (acc + n))
    else copy_out c buf off len (acc + n))
;;

(* The shared worker slab is single-checkout: once pending output is
   consumed, no live ring slice may keep pointing into it — the next
   connection (or pipelined dispatch) reuses the slab from offset 0.
   Any unsent slab-backed remainder is copied into private bytes first,
   so a partial writev/[Would_block] never aliases the slab across
   [Poller.wait]. Runs after every consume; [slab_pos > 0] is the cheap
   gate — it is nonzero exactly while this connection holds unchecked-out
   slab bytes. *)
let release_slab c =
  if c.slab_pos > 0
  then (
    (match c.slab with
     | Some slab ->
       for i = 0 to c.out.cnt - 1 do
         let j = ring_idx c.out i in
         if c.out.d.(j) == slab
         then (
           assert (
             c.out.o.(j) >= 0
             && c.out.l.(j) >= 0
             && c.out.o.(j) + c.out.l.(j) <= Bytes.length slab);
           c.out.d.(j) <- Bytes.sub slab c.out.o.(j) c.out.l.(j);
           c.out.o.(j) <- 0)
       done
     | None -> ());
    c.slab_pos <- 0)
;;

let read_out c buf ~off ~len =
  assert (off >= 0);
  assert (len >= 0);
  assert (off + len <= Bytes.length buf);
  let n = copy_out c buf off len 0 in
  release_slab c;
  post_drain c;
  n
;;

(* Advances past [n] pending output bytes without copying — used by the
   vectored socket writer. Same post-drain contract as [read_out]. *)
let rec advance_out c n acc =
  if acc >= n || c.out.cnt = 0
  then acc
  else (
    let i = ring_idx c.out 0 in
    let k = min c.out.l.(i) (n - acc) in
    c.out.o.(i) <- c.out.o.(i) + k;
    c.out.l.(i) <- c.out.l.(i) - k;
    c.out_len <- c.out_len - k;
    if c.out.l.(i) = 0 then ignore (ring_pop c.out);
    advance_out c n (acc + k))
;;

let out_advance c n =
  assert (n >= 0);
  assert (n <= c.out_len);
  ignore (advance_out c n 0);
  release_slab c;
  post_drain c
;;

(* Fills the connection's reusable writev arrays with up to [writev_cap]
   leading pending slices in wire order and returns the slice count.
   Allocation-free; consume with [Writev.writev_arrays] + [out_advance]. *)
let pending_writev c =
  let n = min writev_cap c.out.cnt in
  for i = 0 to n - 1 do
    let j = ring_idx c.out i in
    c.wv.wv_d.(i) <- c.out.d.(j);
    c.wv.wv_o.(i) <- c.out.o.(j);
    c.wv.wv_l.(i) <- c.out.l.(j)
  done;
  n
;;

let writev_view c = c.wv

let close c =
  c.st <- Closed;
  c.stream <- None;
  (match c.pending_upgrade with
   | Some _ ->
     c.pending_upgrade <- None;
     if c.upgrade_held
     then (
       (match c.upgrade_gate with
        | Some g -> g.release ()
        | None -> ());
       c.upgrade_held <- false)
   | None -> ());
  Buffers.clear c.inbuf;
  c.out <- ring_create 16;
  c.out_len <- 0
;;

let take_upgrade c =
  match c.pending_upgrade with
  | Some fn when c.st = Upgraded ->
    c.pending_upgrade <- None;
    c.upgrade_held <- false;
    Some fn
  | _ -> None
;;

let take_input c = Buffers.to_bytes c.inbuf
