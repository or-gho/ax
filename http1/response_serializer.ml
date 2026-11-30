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
  let hdr_ok = ref true in
  let status_ok = ref true in
  status_ok :=
    (put_str w version
    && put_char w ' '
    && put_uint w code
    && (reason = "" || (put_char w ' ' && put_str w reason))
    && put_str w "\r\n");
  if !status_ok then
    Ax_types.Headers.iter
      (fun name value ->
        if !hdr_ok then
          hdr_ok :=
            (put_str w name
            && put_str w ": "
            && put_str w value
            && put_str w "\r\n"))
      headers;
  !status_ok
  && !hdr_ok
  && ((has_cl || has_te)
      || (put_str w "content-length: " && put_uint w body_len && put_str w "\r\n"))
  && put_str w "\r\n"
  && put_body w body

let[@inline] [@zero_alloc] digits n =
  let rec go n acc = if n < 10 then acc else go (n / 10) (acc + 1) in
  go n 1

let serialize resp =
  match Ax_types.Body.take (Ax_types.Response.body resp) with
  | None -> Error (Ax_types.Error.Internal { message = "response body already consumed" })
  | Some body ->
    (* Two-pass: measure the exact wire length, allocate once, emit. *)
    let status = Ax_types.Response.status resp in
    let code = Ax_types.Status.code status in
    assert (code >= 100 && code <= 599);
    let reason = Ax_types.Status.reason status in
    let version = Ax_types.Version.to_string (Ax_types.Response.version resp) in
    let headers = Ax_types.Response.headers resp in
    let hlen = ref 0 in
    Ax_types.Headers.iter
      (fun name value -> hlen := !hlen + String.length name + String.length value + 4)
      headers;
    let body_len = String.length body in
    let need_cl =
      not (Ax_types.Headers.mem headers "content-length")
      && not (Ax_types.Headers.mem headers "transfer-encoding")
    in
    let cl_len = if need_cl then 16 + digits body_len + 2 else 0 in
    let need =
      String.length version + 1 + 3
      + (if reason = "" then 0 else 1 + String.length reason) + 2
      + !hlen + cl_len + 2 + body_len
    in
    let buf = Bytes.create need in
    let w = { buf; pos = 0; limit = need } in
    if emit resp body w && w.pos = need then Ok buf
    else Error (Ax_types.Error.Internal { message = "serialize_into buffer too small" })

let serialize_into resp ~buf ~off ~len =
  assert (off >= 0 && len >= 0 && off + len <= Bytes.length buf);
  match Ax_types.Body.take (Ax_types.Response.body resp) with
  | None -> Error (Ax_types.Error.Internal { message = "response body already consumed" })
  | Some body ->
    let w = { buf; pos = off; limit = off + len } in
    if emit resp body w then Ok (w.pos - off)
    else Error (Ax_types.Error.Internal { message = "serialize_into buffer too small" })
