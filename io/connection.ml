type state =
  | Reading_head
  | Reading_body
  | Handling
  | Writing
  | Keep_alive
  | Closing
  | Closed

type t = {
  app : Core.App.t;
  limits : Http1.Limits.t;
  mutable parser : Http1.Request_parser.t;
  inbuf : Buffers.t;
  outbuf : Buffers.t;
  scratch : bytes;
  mutable st : state;
  mutable closing : bool;
  mutable first_error : Ax_types.Error.t option;
}

let scratch_size = 16384

let create ?limits app =
  let lim = match limits with Some l -> l | None -> Http1.Limits.default in
  {
    app;
    limits = lim;
    parser = Http1.Request_parser.create ~limits:lim ();
    inbuf = Buffers.create 65536;
    outbuf = Buffers.create 262144;
    scratch = Bytes.create scratch_size;
    st = Reading_head;
    closing = false;
    first_error = None;
  }

let state c = c.st
let error c = c.first_error
let readable c = Buffers.length c.outbuf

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

let serialize_into_out c resp =
  (* Fast path: emit straight into the 16 KiB scratch slice — no intermediate
     [Bytes.create]. On [Error] the body was NOT consumed (serialize_into
     takes it only after a successful emit), so the exact-size [serialize]
     fallback still works for oversized responses. *)
  match
    Http1.Response_serializer.serialize_into resp ~buf:c.scratch ~off:0
      ~len:scratch_size
  with
  | Ok n -> ignore (Buffers.write c.outbuf c.scratch ~off:0 ~len:n)
  | Error _ ->
    match Http1.Response_serializer.serialize resp with
    | Ok bytes ->
      ignore (Buffers.write c.outbuf bytes ~off:0 ~len:(Bytes.length bytes))
    | Error e ->
      if c.first_error = None then c.first_error <- Some e;
      c.closing <- true

let dispatch c req =
  c.st <- Handling;
  c.closing <- not (keep_alive req);
  let resp = Core.App.handle c.app req in
  serialize_into_out c resp;
  Http1.Request_parser.reset c.parser;
  c.st <- Writing

let fail_with c e =
  if c.first_error = None then c.first_error <- Some e;
  let resp = Core.Error_handling.of_error e in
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
        Http1.Request_parser.feed c.parser ~buf:c.scratch ~off:0 ~len:n
      in
      Buffers.consume c.inbuf consumed;
      match res with
      | Http1.Request_parser.Need_more_bytes p ->
        c.parser <- p;
        if consumed > 0 && Buffers.length c.inbuf > 0 then pump_loop c
      | Http1.Request_parser.Request (req, p) ->
        c.parser <- p;
        c.st <- Reading_head;
        dispatch c req;
        if c.st <> Writing then pump_loop c
      | Http1.Request_parser.Error e -> fail_with c e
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

let read_out c buf ~off ~len =
  assert (off >= 0);
  assert (len >= 0);
  assert (off + len <= Bytes.length buf);
  let n = Buffers.read c.outbuf buf ~off ~len in
  Buffers.consume c.outbuf n;
  if Buffers.length c.outbuf = 0 then begin
    match c.st with
    | Writing ->
      c.st <- (if c.closing then Closed else Keep_alive);
      if c.st = Keep_alive then pump c
    | Closing -> c.st <- Closed
    | _ -> ()
  end;
  n

let close c =
  c.st <- Closed;
  Buffers.clear c.inbuf;
  Buffers.clear c.outbuf
