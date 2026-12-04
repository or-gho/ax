let encode_chunk payload =
  if payload = ""
  then ""
  else (
    let len = String.length payload in
    let hex = Printf.sprintf "%x" len in
    let out = hex ^ "\r\n" ^ payload ^ "\r\n" in
    assert (String.ends_with ~suffix:"\r\n" out);
    assert (String.length out = String.length hex + 2 + len + 2);
    out)
;;

let final_chunk = "0\r\n\r\n"

let chunked_te headers =
  match Ax_types.Headers.get headers "transfer-encoding" with
  | None -> false
  | Some v ->
    List.exists
      (fun t -> String.lowercase_ascii (String.trim t) = "chunked")
      (String.split_on_char ',' v)
;;

(* Top-level tail-recursive header emitter: no per-call closure or
   intermediate [name ^ ": " ^ value ^ "\r\n"] allocation. *)
let rec add_header_lines buf = function
  | [] -> ()
  | (name, value) :: rest ->
    Buffer.add_string buf name;
    Buffer.add_string buf ": ";
    Buffer.add_string buf value;
    Buffer.add_string buf "\r\n";
    add_header_lines buf rest
;;

let head_string resp headers =
  let status = Ax_types.Response.status resp in
  let code = Ax_types.Status.code status in
  assert (code >= 100 && code <= 599);
  let buf = Buffer.create 256 in
  let version = Ax_types.Version.to_string (Ax_types.Response.version resp) in
  let reason = Ax_types.Status.reason status in
  Buffer.add_string buf version;
  Buffer.add_char buf ' ';
  Buffer.add_string buf (string_of_int code);
  if reason <> ""
  then (
    Buffer.add_char buf ' ';
    Buffer.add_string buf reason);
  Buffer.add_string buf "\r\n";
  add_header_lines buf (Ax_types.Headers.to_list headers);
  Buffer.add_string buf "\r\n";
  let head_len = Buffer.length buf in
  assert (head_len >= 4);
  assert (Buffer.nth buf (head_len - 4) = '\r');
  assert (Buffer.nth buf (head_len - 3) = '\n');
  assert (Buffer.nth buf (head_len - 2) = '\r');
  assert (Buffer.nth buf (head_len - 1) = '\n');
  Buffer.contents buf
;;

(* Case-insensitive compare of [name] against an already-lowercase literal;
   equivalent to [String.lowercase_ascii name = lit] but allocation-free. *)
let ci_is name lit =
  let n = String.length name in
  if n <> String.length lit
  then false
  else (
    let rec go i =
      i >= n
      ||
      let a = Char.code (String.unsafe_get name i) in
      let a = if a >= 65 && a <= 90 then a + 32 else a in
      a = Char.code (String.unsafe_get lit i) && go (i + 1)
    in
    go 0)
;;

let rec uint_len n = if n < 10 then 1 else 1 + uint_len (n / 10)

let rec write_uint buf pos n =
  if n < 10
  then (
    Bytes.unsafe_set buf pos (Char.unsafe_chr (48 + n));
    pos + 1)
  else (
    let p = write_uint buf pos (n / 10) in
    Bytes.unsafe_set buf p (Char.unsafe_chr (48 + (n mod 10)));
    p + 1)
;;

(* Lowercase hexadecimal digits; used by the chunked framing writer. *)
let hex_digit n = if n < 10 then Char.unsafe_chr (48 + n) else Char.unsafe_chr (87 + n)

let rec write_hex buf pos n =
  if n < 16
  then (
    Bytes.unsafe_set buf pos (hex_digit n);
    pos + 1)
  else (
    let p = write_hex buf pos (n lsr 4) in
    Bytes.unsafe_set buf p (hex_digit (n land 15));
    p + 1)
;;

let blit_str buf pos s =
  let l = String.length s in
  Bytes.blit_string s 0 buf pos l;
  pos + l
;;

let set2 buf pos a b =
  Bytes.unsafe_set buf pos a;
  Bytes.unsafe_set buf (pos + 1) b;
  pos + 2
;;

(* Exact head length in bytes; must mirror [emit_head] precisely. *)
let head_length resp hlen inject_cl body_len =
  let status = Ax_types.Response.status resp in
  let code = Ax_types.Status.code status in
  assert (code >= 100 && code <= 599);
  let reason = Ax_types.Status.reason status in
  let rlen = if reason = "" then 0 else 1 + String.length reason in
  (* version is always 8 chars ("HTTP/1.x"); code is always 3 digits. *)
  8
  + 1
  + 3
  + rlen
  + 2
  + hlen
  + (if inject_cl then String.length "content-length" + 2 + uint_len body_len + 2 else 0)
  + 2
;;

(* [prepared] carries the full framing decision plus the encoded body.
   [plan] fills every field except [wire] (left [""]) WITHOUT consuming
   the single-use body — [Body.length] substitutes for [Body.take] — so
   callers can measure the exact wire size and pre-flight a destination
   buffer. [finish_plan] then takes the body, builds [wire], and asserts
   its length matches the precomputed wire length ([total - head_len]).
   Splitting the phases lets
   [serialize_into] reject an undersized buffer BEFORE consuming the
   body, leaving the [serialize] fallback viable. *)
type prepared =
  { headers : Ax_types.Headers.t
  ; inject_cl : bool
  ; body_len : int
  ; chunked : bool
  ; head_len : int
  ; total : int
  ; mutable wire : string
  }

(* One pass over headers: detect framing fields and measure serialized
   header bytes; [ci_is] avoids the per-field lowercase copies of
   [Headers.mem]. The accumulator packs (cl, te, bytes) into one int —
   bit0 = transfer-encoding, bit1 = content-length, rest = byte count —
   so the loop allocates nothing per header and returns an immediate.
   Top-level tail recursion over [Headers.to_list]: zero closure
   allocation per response. *)
let rec header_stats_loop acc = function
  | [] -> acc
  | (name, value) :: rest ->
    let b = (acc lsr 2) + String.length name + String.length value + 4 in
    let flags =
      (if ci_is name "content-length" then 2 else 0)
      lor if ci_is name "transfer-encoding" then 1 else 0
    in
    header_stats_loop ((b lsl 2) lor (acc land 3) lor flags) rest
;;

let header_stats headers = header_stats_loop 0 (Ax_types.Headers.to_list headers)

let status_allows_body resp =
  let code = Ax_types.Status.code (Ax_types.Response.status resp) in
  not ((code >= 100 && code < 200) || code = 204 || code = 304)
;;

let rec hex_len n = if n < 16 then 1 else 1 + hex_len (n lsr 4)

let plan resp =
  let body_t = Ax_types.Response.body resp in
  if Ax_types.Body.is_stream body_t
  then
    Error
      (Ax_types.Error.Internal
         { message = "streaming body requires incremental serialization" })
  else (
    let headers = Ax_types.Response.headers resp in
    let st = header_stats headers in
    let has_cl = st land 2 <> 0 in
    let has_te = st land 1 <> 0 in
    let hlen = st lsr 2 in
    (* 1xx/204/304 forbid a body: never inject Content-Length there. *)
    let inject_cl = (not has_cl) && (not has_te) && status_allows_body resp in
    let chunked = has_te && chunked_te headers in
    let body_len = Ax_types.Body.length body_t in
    let wire_len =
      if chunked
      then
        (* [encode_chunk body ^ final_chunk]: empty payloads emit only the
           terminal chunk; non-empty add [hex(len)\\r\\n + body + \\r\\n]. *)
        if body_len = 0
        then String.length final_chunk
        else hex_len body_len + 2 + body_len + 2 + String.length final_chunk
      else body_len
    in
    let head_len = head_length resp hlen inject_cl body_len in
    Ok
      { headers
      ; inject_cl
      ; body_len
      ; chunked
      ; head_len
      ; total = head_len + wire_len
      ; wire = ""
      })
;;

(* Consuming half of [plan]: takes the single-use body, builds [wire],
   and asserts its length matches the precomputed [wire_len]. Chunked
   framing is written directly into a sized [Bytes.t] instead of
   allocating an intermediate [encode_chunk] string and concatenating it
   with [final_chunk]. *)
let finish_plan resp p =
  match Ax_types.Body.take (Ax_types.Response.body resp) with
  | None -> Error (Ax_types.Error.Internal { message = "response body already consumed" })
  | Some body ->
    let wire =
      if not p.chunked
      then body
      else (
        let out = Bytes.create (p.total - p.head_len) in
        let pos =
          if p.body_len = 0
          then 0
          else (
            let pos = write_hex out 0 p.body_len in
            let pos = set2 out pos '\r' '\n' in
            let pos = blit_str out pos body in
            set2 out pos '\r' '\n')
        in
        let pos = blit_str out pos final_chunk in
        assert (pos = Bytes.length out);
        Bytes.unsafe_to_string out)
    in
    (* [total - head_len] is the precomputed wire length. *)
    assert (String.length wire = p.total - p.head_len);
    p.wire <- wire;
    Ok p
;;

(* Top-level tail-recursive header emitter over [Bytes.t]: the previous
   [Headers.fold] closure captured [buf] and allocated on every response. *)
let rec emit_headers buf pos = function
  | [] -> pos
  | (name, value) :: rest ->
    let pos = blit_str buf pos name in
    let pos = set2 buf pos ':' ' ' in
    let pos = blit_str buf pos value in
    emit_headers buf (set2 buf pos '\r' '\n') rest
;;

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
  let pos = emit_headers buf pos (Ax_types.Headers.to_list p.headers) in
  let pos =
    if p.inject_cl
    then (
      let q = blit_str buf pos "content-length: " in
      let q = write_uint buf q p.body_len in
      set2 buf q '\r' '\n')
    else pos
  in
  set2 buf pos '\r' '\n'
;;

let serialize resp =
  match plan resp with
  | Error e -> Error e
  | Ok p ->
    (match finish_plan resp p with
     | Error e -> Error e
     | Ok p ->
       let out = Bytes.create p.total in
       let pos = emit_head out 0 resp p in
       assert (pos = p.head_len);
       Bytes.blit_string p.wire 0 out pos (String.length p.wire);
       Ok out)
;;

let serialize_into resp ~buf ~off ~len =
  assert (off >= 0 && len >= 0 && off + len <= Bytes.length buf);
  match plan resp with
  | Error e -> Error e
  | Ok p ->
    (* Size check runs BEFORE [finish_plan] consumes the body, so an
       undersized buffer leaves the response serializable via [serialize]. *)
    if p.total > len
    then Error (Ax_types.Error.Internal { message = "serialize_into buffer too small" })
    else (
      match finish_plan resp p with
      | Error e -> Error e
      | Ok p ->
        let pos = emit_head buf off resp p in
        assert (pos = off + p.head_len);
        Bytes.blit_string p.wire 0 buf pos (String.length p.wire);
        Ok p.total)
;;

(* Allocation-free twin of [plan]'s total: same helpers, scalar locals
   only — used by hot callers ([io` connection]) that pre-flight a slab
   on every response. Returns [-1] when the response cannot be
   serialized; the caller then falls back to [serialize], which surfaces
   the real [Error]. *)
let serialized_size resp =
  let body_t = Ax_types.Response.body resp in
  if Ax_types.Body.is_stream body_t
  then -1
  else (
    let headers = Ax_types.Response.headers resp in
    let st = header_stats headers in
    let has_cl = st land 2 <> 0 in
    let has_te = st land 1 <> 0 in
    let hlen = st lsr 2 in
    let inject_cl = (not has_cl) && (not has_te) && status_allows_body resp in
    let chunked = has_te && chunked_te headers in
    let body_len = Ax_types.Body.length body_t in
    let wire_len =
      if chunked
      then
        if body_len = 0
        then String.length final_chunk
        else hex_len body_len + 2 + body_len + 2 + String.length final_chunk
      else body_len
    in
    let head_len = head_length resp hlen inject_cl body_len in
    head_len + wire_len)
;;

(* Drops framing headers for stream responses; top-level recursion keeps
   the per-response path closure-allocation-free. *)
let rec filter_framing_headers version acc = function
  | [] -> List.rev acc
  | (name, value) :: rest ->
    let ln = String.lowercase_ascii name in
    if
      ln = "content-length"
      || ln = "transfer-encoding"
      || (version = Ax_types.Version.Http10 && ln = "connection")
    then filter_framing_headers version acc rest
    else filter_framing_headers version ((name, value) :: acc) rest
;;

let serialize_stream_headers resp =
  let headers = Ax_types.Response.headers resp in
  let version = Ax_types.Response.version resp in
  let kept = filter_framing_headers version [] (Ax_types.Headers.to_list headers) in
  if not (status_allows_body resp)
  then
    (* 1xx/204/304 forbid a body: emit bare headers with no framing fields.
       [`Close_delimited] is returned only to satisfy the variant; callers
       must not write body bytes for these statuses. *)
    head_string resp (Ax_types.Headers.of_list_exn kept), `Close_delimited
  else (
    match version with
    | Ax_types.Version.Http11 ->
      let h = Ax_types.Headers.of_list_exn (("transfer-encoding", "chunked") :: kept) in
      head_string resp h, `Chunked
    | Ax_types.Version.Http10 ->
      let h = Ax_types.Headers.of_list_exn (("connection", "close") :: kept) in
      head_string resp h, `Close_delimited)
;;
