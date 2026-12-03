(* Writer state for emitting a response directly into a caller-owned slice.
   [limit] is the absolute end offset; every put checks bounds so
   [serialize_into] can fail cleanly on a too-small buffer. *)
type w = { buf : bytes; mutable pos : int; limit : int }

let[@inline] [@zero_alloc] put_str w s =
  let n = String.length s in
  if w.pos + n > w.limit then false
  else begin
    Bytes.blit_string s 0 w.buf w.pos n;
    w.pos <- w.pos + n;
    true
  end

let[@inline] [@zero_alloc] put_char w c =
  if w.pos + 1 > w.limit then false
  else begin
    Bytes.unsafe_set w.buf w.pos c;
    w.pos <- w.pos + 1;
    true
  end

let[@inline] [@zero_alloc] rec put_uint w n =
  (* writes the decimal digits of [n >= 0], most significant first *)
  if n >= 10 then
    put_uint w (n / 10)
    &&
    let d = n mod 10 in
    put_char w (Char.chr (Char.code '0' + d))
  else put_char w (Char.chr (Char.code '0' + n))

let[@inline] [@zero_alloc] put_body w body =
  let n = String.length body in
  if w.pos + n > w.limit then false
  else begin
    Bytes.blit_string body 0 w.buf w.pos n;
    w.pos <- w.pos + n;
    true
  end

let status_allows_body resp =
  let code = Ax_types.Status.code (Ax_types.Response.status resp) in
  not ((code >= 100 && code < 200) || code = 204 || code = 304)

(* Emits status line, headers, optional Content-Length, blank line, and body
   in wire order. Returns [false] on the first write that would exceed
   [w.limit]; partial output is allowed because callers only inspect the
   buffer on [Ok]. *)
let emit resp body w =
  let status = Ax_types.Response.status resp in
  let code = Ax_types.Status.code status in
  assert (code >= 100 && code <= 599);
  let reason = Ax_types.Status.reason status in
  let version = Ax_types.Version.to_string (Ax_types.Response.version resp) in
  let headers = Ax_types.Response.headers resp in
  let has_cl = Ax_types.Headers.mem headers "content-length" in
  let has_te = Ax_types.Headers.mem headers "transfer-encoding" in
  let body_len = String.length body in
  let status_ok =
    put_str w version
    && put_char w ' '
    && put_uint w code
    && (reason = "" || (put_char w ' ' && put_str w reason))
    && put_str w "\r\n"
  in
  let headers_ok =
    status_ok
    &&
    Ax_types.Headers.fold
      (fun acc name value ->
        acc
        && (put_str w name
           && put_str w ": "
           && put_str w value
           && put_str w "\r\n"))
      true headers
  in
  headers_ok
  && ((has_cl || has_te || not (status_allows_body resp))
      || (put_str w "content-length: "
          && put_uint w body_len
          && put_str w "\r\n"))
  && put_str w "\r\n"
  && put_body w body

let encode_chunk payload =
  if payload = "" then ""
  else begin
    let len = String.length payload in
    let hex = Printf.sprintf "%x" len in
    let out = hex ^ "\r\n" ^ payload ^ "\r\n" in
    assert (String.ends_with ~suffix:"\r\n" out);
    assert (String.length out = String.length hex + 2 + len + 2);
    out
  end

let final_chunk = "0\r\n\r\n"

let is_chunked_token t = String.lowercase_ascii (String.trim t) = "chunked"

let chunked_te headers =
  match Ax_types.Headers.get headers "transfer-encoding" with
  | None -> false
  | Some v -> List.exists is_chunked_token (String.split_on_char ',' v)

(* A fixed body under an explicit [Transfer-Encoding: chunked] must be
   framed — emitting raw bytes would produce a corrupt response. *)
let fixed_wire resp body =
  if chunked_te (Ax_types.Response.headers resp) then
    encode_chunk body ^ final_chunk
  else body

let head_string resp headers =
  let status = Ax_types.Response.status resp in
  let code = Ax_types.Status.code status in
  assert (code >= 100 && code <= 599);
  let buf = Buffer.create 256 in
  let version = Ax_types.Version.to_string (Ax_types.Response.version resp) in
  let reason = Ax_types.Status.reason status in
  Buffer.add_string buf (version ^ " " ^ string_of_int code);
  if reason <> "" then Buffer.add_string buf (" " ^ reason);
  Buffer.add_string buf "\r\n";
  Ax_types.Headers.iter
    (fun name value -> Buffer.add_string buf (name ^ ": " ^ value ^ "\r\n"))
    headers;
  Buffer.add_string buf "\r\n";
  let head_len = Buffer.length buf in
  assert (head_len >= 4);
  assert (Buffer.nth buf (head_len - 4) = '\r');
  assert (Buffer.nth buf (head_len - 3) = '\n');
  assert (Buffer.nth buf (head_len - 2) = '\r');
  assert (Buffer.nth buf (head_len - 1) = '\n');
  Buffer.contents buf

(* Case-insensitive compare of [name] against an already-lowercase literal;
   equivalent to [String.lowercase_ascii name = lit] but allocation-free. *)
let ci_is name lit =
  let n = String.length name in
  if n <> String.length lit
  then false
  else (
    let rec go i =
      i >= n
      || (let a = Char.code (String.unsafe_get name i) in
          let a = if a >= 65 && a <= 90 then a + 32 else a in
          a = Char.code (String.unsafe_get lit i) && go (i + 1))
    in
    go 0)

let rec uint_len n = if n < 10 then 1 else 1 + uint_len (n / 10)

let rec write_uint buf pos n =
  if n < 10
  then (
    Bytes.unsafe_set buf pos (Char.unsafe_chr (48 + n));
    pos + 1)
  else (
    let p = write_uint buf pos (n / 10) in
    Bytes.unsafe_set buf p (Char.unsafe_chr (48 + n mod 10));
    p + 1)

let blit_str buf pos s =
  let l = String.length s in
  Bytes.blit_string s 0 buf pos l;
  pos + l

let set2 buf pos a b =
  Bytes.unsafe_set buf pos a;
  Bytes.unsafe_set buf (pos + 1) b;
  pos + 2

(* Exact head length in bytes; must mirror [emit_head] precisely. *)
let head_length resp hlen inject_cl body_len =
  let status = Ax_types.Response.status resp in
  let code = Ax_types.Status.code status in
  assert (code >= 100 && code <= 599);
  let reason = Ax_types.Status.reason status in
  let rlen = if reason = "" then 0 else 1 + String.length reason in
  (* version is always 8 chars ("HTTP/1.x"); code is always 3 digits. *)
  8 + 1 + 3 + rlen + 2 + hlen
  + (if inject_cl then String.length "content-length" + 2 + uint_len body_len + 2 else 0)
  + 2

type prepared =
  { headers : Ax_types.Headers.t
  ; inject_cl : bool
  ; body_len : int
  ; wire : string
  ; head_len : int
  ; total : int
  }

(* One pass over headers: detect framing fields and measure serialized
   header bytes; [ci_is] avoids the per-field lowercase copies of
   [Headers.mem]. The accumulator packs (cl, te, bytes) into one int —
   bit0 = transfer-encoding, bit1 = content-length, rest = byte count —
   so the fold allocates nothing per header and returns an immediate. *)
let header_stats headers =
  let acc =
    Ax_types.Headers.fold
      (fun acc name value ->
         let b = (acc lsr 2) + String.length name + String.length value + 4 in
         (b lsl 2)
         lor (acc land 3)
         lor (if ci_is name "content-length" then 2 else 0)
         lor if ci_is name "transfer-encoding" then 1 else 0)
      0
      headers
  in
  acc

let wire_body has_te headers body =
  (* A fixed body under an explicit [Transfer-Encoding: chunked] must be
     framed — emitting raw bytes would produce a corrupt response. *)
  if has_te && chunked_te headers then encode_chunk body ^ final_chunk else body

let prepare resp =
  let body_t = Ax_types.Response.body resp in
  if Ax_types.Body.is_stream body_t then
    Error
      (Ax_types.Error.Internal
         { message = "streaming body requires incremental serialization" })
  else
    match Ax_types.Body.take body_t with
    | None ->
      Error (Ax_types.Error.Internal { message = "response body already consumed" })
    | Some body ->
      let headers = Ax_types.Response.headers resp in
      let st = header_stats headers in
      let has_cl = st land 2 <> 0 in
      let has_te = st land 1 <> 0 in
      let hlen = st lsr 2 in
      (* 1xx/204/304 forbid a body: never inject Content-Length there. *)
      let inject_cl = (not has_cl) && (not has_te) && status_allows_body resp in
      let body_len = String.length body in
      let wire = wire_body has_te headers body in
      let head_len = head_length resp hlen inject_cl body_len in
      Ok
        { headers
        ; inject_cl
        ; body_len
        ; wire
        ; head_len
        ; total = head_len + String.length wire
        }

let emit_head buf pos resp p =
  let status = Ax_types.Response.status resp in
  let code = Ax_types.Status.code status in
  let reason = Ax_types.Status.reason status in
  let pos =
    blit_str buf pos (Ax_types.Version.to_string (Ax_types.Response.version resp))
  in
  Bytes.unsafe_set buf pos ' ';
  let pos = write_uint buf (pos + 1) code in
  let pos =
    if reason = ""
    then pos
    else (
      Bytes.unsafe_set buf pos ' ';
      blit_str buf (pos + 1) reason)
  in
  let pos = set2 buf pos '\r' '\n' in
  let pos =
    Ax_types.Headers.fold
      (fun p name value ->
         let p = blit_str buf p name in
         let p = set2 buf p ':' ' ' in
         let p = blit_str buf p value in
         set2 buf p '\r' '\n')
      pos
      p.headers
  in
  let pos =
    if p.inject_cl
    then
      let q = blit_str buf pos "content-length: " in
      let q = write_uint buf q p.body_len in
      set2 buf q '\r' '\n'
    else pos
  in
  set2 buf pos '\r' '\n'

let serialize resp =
  match prepare resp with
  | Error e -> Error e
  | Ok p ->
    let out = Bytes.create p.total in
    let pos = emit_head out 0 resp p in
    assert (pos = p.head_len);
    Bytes.blit_string p.wire 0 out pos (String.length p.wire);
    Ok out
;;

let serialize_into resp ~buf ~off ~len =
  assert (off >= 0 && len >= 0 && off + len <= Bytes.length buf);
  if Ax_types.Body.is_stream (Ax_types.Response.body resp) then
    Error
      (Ax_types.Error.Internal
         { message = "streaming body requires incremental serialization" })
  else
    (* [Body.contents] is a pure read: the body is taken only after a
       successful emit, so a too-small buffer leaves it unconsumed and the
       caller can retry with [serialize] or a larger slice. *)
    let body = Ax_types.Body.contents (Ax_types.Response.body resp) in
    let wire = fixed_wire resp body in
    let w = { buf; pos = off; limit = off + len } in
    if emit resp wire w then
      (match Ax_types.Body.take (Ax_types.Response.body resp) with
       | Some _ -> Ok (w.pos - off)
       | None ->
         Error (Ax_types.Error.Internal { message = "response body already consumed" }))
    else Error (Ax_types.Error.Internal { message = "serialize_into buffer too small" })

let serialize_stream_headers resp =
  let headers = Ax_types.Response.headers resp in
  let version = Ax_types.Response.version resp in
  let kept =
    Ax_types.Headers.fold
      (fun acc name value ->
        let ln = String.lowercase_ascii name in
        if
          ln = "content-length" || ln = "transfer-encoding"
          || (version = Ax_types.Version.Http10 && ln = "connection")
        then acc
        else (name, value) :: acc)
      [] headers
    |> List.rev
  in
  if not (status_allows_body resp) then
    (* 1xx/204/304 forbid a body: emit bare headers with no framing fields.
       [`Close_delimited] is returned only to satisfy the variant; callers
       must not write body bytes for these statuses. *)
    (head_string resp (Ax_types.Headers.of_list_exn kept), `Close_delimited)
  else
    match version with
    | Ax_types.Version.Http11 ->
      let h =
        Ax_types.Headers.of_list_exn (("transfer-encoding", "chunked") :: kept)
      in
      (head_string resp h, `Chunked)
    | Ax_types.Version.Http10 ->
      let h = Ax_types.Headers.of_list_exn (("connection", "close") :: kept) in
      (head_string resp h, `Close_delimited)
