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

let status_allows_body resp =
  let code = Ax_types.Status.code (Ax_types.Response.status resp) in
  not ((code >= 100 && code < 200) || code = 204 || code = 304)
;;

(* Top-level tail-recursive header emitter: no per-call closure or
   intermediate [name ^ ": " ^ value ^ "\r\n"] allocation. *)
let rec add_header_lines buf = function
  | [] -> ()
  | f :: rest ->
    Buffer.add_string buf (Ax_types.Headers.field_name f);
    Buffer.add_string buf ": ";
    Buffer.add_string buf (Ax_types.Headers.field_value f);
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
  add_header_lines buf (Ax_types.Headers.fields headers);
  Buffer.add_string buf "\r\n";
  let head_len = Buffer.length buf in
  assert (head_len >= 4);
  assert (Buffer.nth buf (head_len - 4) = '\r');
  assert (Buffer.nth buf (head_len - 3) = '\n');
  assert (Buffer.nth buf (head_len - 2) = '\r');
  assert (Buffer.nth buf (head_len - 1) = '\n');
  Buffer.contents buf
;;

let[@inline] [@zero_alloc] rec uint_len n = if n < 10 then 1 else 1 + uint_len (n / 10)

let[@inline] [@zero_alloc] rec write_uint buf pos n =
  if n < 10
  then (
    Bytes.unsafe_set buf pos (Char.unsafe_chr (48 + n));
    pos + 1)
  else (
    let p = write_uint buf pos (n / 10) in
    Bytes.unsafe_set buf p (Char.unsafe_chr (48 + n mod 10));
    p + 1)

(* Lowercase hexadecimal digits; used by the chunked framing writer. *)
let[@inline] [@zero_alloc] hex_digit n = if n < 10 then Char.unsafe_chr (48 + n) else Char.unsafe_chr (87 + n)

let[@inline] [@zero_alloc] rec write_hex buf pos n =
  if n < 16
  then (
    Bytes.unsafe_set buf pos (hex_digit n);
    pos + 1)
  else (
    let p = write_hex buf pos (n lsr 4) in
    Bytes.unsafe_set buf p (hex_digit (n land 15));
    p + 1)
;;

let[@inline] [@zero_alloc] blit_str buf pos s =
  let l = String.length s in
  Bytes.blit_string s 0 buf pos l;
  pos + l

let[@inline] [@zero_alloc] set2 buf pos a b =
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
;;

(* Unboxed planning state: scalar fields and one boxed [headers] pointer,
   held in registers/stack slots — zero heap block per [plan] call.
   [total = -1] marks a non-serializable (streaming) response; callers
   map it to the same [Error] the old result-returning [plan] produced. *)
type prepared =
  #{ headers : Ax_types.Headers.t
   ; inject_cl : bool
   ; body_len : int
   ; chunked : bool
   ; head_len : int
   ; total : int }

(* One pass over fields via the zero-allocation [Headers.field_*]
   accessors: accumulates (content-length, transfer-encoding, bytes)
   packed into one int — bit0 = transfer-encoding, bit1 = content-length,
   rest = serialized header byte count. Works identically for [Fstr] and
   span-backed fields without materializing strings. *)
let rec stat_fields acc = function
  | [] -> acc
  | f :: rest ->
    let b =
      (acc lsr 2)
      + Ax_types.Headers.field_name_len f
      + Ax_types.Headers.field_value_len f
      + 4
    in
    stat_fields
      ((b lsl 2)
       lor (acc land 3)
       lor (if Ax_types.Headers.field_name_eq f "content-length" then 2 else 0)
       lor (if Ax_types.Headers.field_name_eq f "transfer-encoding" then 1 else 0))
      rest

let header_stats headers = stat_fields 0 (Ax_types.Headers.fields headers)
;;

(* True when a [transfer-encoding] field carries a [chunked] token —
   allocation-free for both string- and span-backed fields via
   [Headers.field_value_has_token]. *)
let rec te_has_chunked = function
  | [] -> false
  | f :: rest ->
    (Ax_types.Headers.field_name_eq f "transfer-encoding"
     && Ax_types.Headers.field_value_has_token f "chunked")
    || te_has_chunked rest

let chunked_te headers =
  te_has_chunked (Ax_types.Headers.fields headers)
;;

let[@inline] [@zero_alloc] rec hex_len n = if n < 16 then 1 else 1 + hex_len (n lsr 4)

(* [plan resp] computes the full framing decision WITHOUT consuming the
   body and WITHOUT heap-allocating: the result is an unboxed record.
   The size check inside [serialize_into] runs before the body is taken,
   so a failed [serialize_into] leaves [serialize] viable. *)
let plan resp =
  let body_t = Ax_types.Response.body resp in
  if Ax_types.Body.is_stream body_t
  then
    #{ headers = Ax_types.Response.headers resp
     ; inject_cl = false
     ; body_len = 0
     ; chunked = false
     ; head_len = 0
     ; total = -1 }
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
    #{ headers
     ; inject_cl
     ; body_len
     ; chunked
     ; head_len
     ; total = head_len + wire_len })
;;

let rec emit_kv buf pos = function
  | [] -> pos
  | f :: rest ->
    let pos = blit_str buf pos (Ax_types.Headers.field_name f) in
    let pos = set2 buf pos ':' ' ' in
    let pos = blit_str buf pos (Ax_types.Headers.field_value f) in
    emit_kv buf (set2 buf pos '\r' '\n') rest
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
  let pos = emit_kv buf pos (Ax_types.Headers.fields p.#headers) in
  let pos =
    if p.#inject_cl
    then
      let q = blit_str buf pos "content-length: " in
      let q = write_uint buf q p.#body_len in
      set2 buf q '\r' '\n'
    else pos
  in
  set2 buf pos '\r' '\n'
;;

(* Consuming half of [plan]: takes the single-use body, builds the wire
   bytes, emits the head, and returns the byte count written. The caller
   must have already verified [p.total <= len] so an undersized buffer
   never consumes the body. *)
let emit_planned resp p ~buf ~off =
  match Ax_types.Body.take (Ax_types.Response.body resp) with
  | None ->
    Error (Ax_types.Error.Internal { message = "response body already consumed" })
  | Some body ->
    let pos = emit_head buf off resp p in
    assert (pos = off + p.#head_len);
    (* Chunked framing is written straight into [buf]: no intermediate
       [encode_chunk] string, concatenation, or sized [Bytes.t]. *)
    let pos =
      if not p.#chunked
      then blit_str buf pos body
      else if p.#body_len = 0
      then blit_str buf pos final_chunk
      else
        let pos = write_hex buf pos p.#body_len in
        let pos = set2 buf pos '\r' '\n' in
        let pos = blit_str buf pos body in
        let pos = set2 buf pos '\r' '\n' in
        blit_str buf pos final_chunk
    in
    assert (pos = off + p.#total);
    Ok p.#total
;;

let serialize resp =
  let p = plan resp in
  if p.#total < 0
  then
    Error
      (Ax_types.Error.Internal
         { message = "streaming body requires incremental serialization" })
  else
    let out = Bytes.create p.#total in
    (match emit_planned resp p ~buf:out ~off:0 with
     | Error e -> Error e
     | Ok _ -> Ok out)
;;

let serialize_into resp ~buf ~off ~len =
  assert (off >= 0 && len >= 0 && off + len <= Bytes.length buf);
  let p = plan resp in
  if p.#total < 0
  then
    Error
      (Ax_types.Error.Internal
         { message = "streaming body requires incremental serialization" })
  else if p.#total > len
  then Error (Ax_types.Error.Internal { message = "serialize_into buffer too small" })
  else emit_planned resp p ~buf ~off
;;

(* Exact byte count [serialize] would emit, WITHOUT consuming the body —
   literally [plan]'s total. Returns [-1] for streaming bodies; the
   caller falls back to [serialize], which surfaces the real [Error].
   Single-use consumption is not observable without taking the body, so
   an already-consumed body still reports its would-be size;
   [serialize]/[serialize_into] remain authoritative. *)
let serialized_size resp =
  match plan resp with
  | #{ total; _ } -> total
;;

(* Drops framing headers for stream responses; top-level recursion over
   [Headers.fields] keeps the per-response path closure-allocation-free.
   Kept fields are materialized to pairs for [Headers.of_list_exn]. *)
let rec filter_framing_headers version acc = function
  | [] -> List.rev acc
  | f :: rest ->
    let name = Ax_types.Headers.field_name f in
    let ln = String.lowercase_ascii name in
    if
      ln = "content-length"
      || ln = "transfer-encoding"
      || (version = Ax_types.Version.Http10 && ln = "connection")
    then filter_framing_headers version acc rest
    else
      filter_framing_headers version
        ((name, Ax_types.Headers.field_value f) :: acc)
        rest
;;

let serialize_stream_headers resp =
  let headers = Ax_types.Response.headers resp in
  let version = Ax_types.Response.version resp in
  let kept = filter_framing_headers version [] (Ax_types.Headers.fields headers) in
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
;;
