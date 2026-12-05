type t = {
  limits : Limits.t;
  mutable buf : Buffer.t option;
  mutable finished : bool;
}

type result =
  | Need_more_bytes of t
  | Headers of Ax_types.Headers.t * t
  | Error of Ax_types.Error.t

(* [Found2]/[Found4] carry the index where the header fields end; the
   constructor tag encodes the terminator width — 2 for the empty-line
   terminator of an empty header block (a lone CRLF), 4 for CRLFCRLF.
   Two 1-field constructors keep the same single-word block as the former
   [Found of int] on the hot path. *)
type fend =
  | Need_more
  | Bad of string
  | Found2 of int
  | Found4 of int

(* Top-level byte scanners: a [let rec] inside a function body would allocate
   a fresh closure on every call, so all hot-path recursion lives here. *)
let rec find_lf block i stop =
  if i >= stop || Bytes.unsafe_get block i = '\n' then i
  else find_lf block (i + 1) stop

let rec find_colon block i stop =
  if i >= stop then -1
  else if Bytes.unsafe_get block i = ':' then i
  else find_colon block (i + 1) stop

let rec find_end_scan b i stop =
  if i >= stop then Need_more
  else
    let c = Bytes.unsafe_get b i in
    if c = '\r' then
      if
        i + 3 < stop
        && Bytes.unsafe_get b (i + 1) = '\n'
        && Bytes.unsafe_get b (i + 2) = '\r'
        && Bytes.unsafe_get b (i + 3) = '\n'
      then Found4 i
      else if i + 1 < stop then
        if Bytes.unsafe_get b (i + 1) = '\n' then find_end_scan b (i + 2) stop
        else Bad "bare CR in header block"
      else Need_more
    else if c = '\n' then Bad "bare LF in header block"
    else find_end_scan b (i + 1) stop

(* Scans [b[start..stop)] for the header-block terminator, mirroring the
   original whole-buffer [find_end] exactly: bare CR/LF are errors, a
   truncated tail is [Need_more]. A header section opening with CRLF is the
   empty-line terminator of an empty header block: [Found2 start]. *)
let find_end b start stop =
  if
    start + 1 < stop
    && Bytes.unsafe_get b start = '\r'
    && Bytes.unsafe_get b (start + 1) = '\n'
  then Found2 start
  else find_end_scan b start stop

let[@inline] [@zero_alloc] is_space_code c = c = 32 || c = 9 || c = 10 || c = 11 || c = 12 || c = 13

(* Parses the header block [block[0..blen)] into span-backed fields with zero
   intermediate strings. Line structure and error precedence match the
   previous string-based implementation: missing-colon fails during the
   scan, then the count limit, then per-field validation via
   [Headers.of_fields]. *)
(* Cold-path variant of [parse_headers] for header blocks larger than the
   signed 16-bit span range ([blen > 32767], only reachable when a user
   raises [Limits.max_header_bytes] past the default 16384). Produces the
   same fields as strings and validates through [Headers.of_list], keeping
   error precedence identical: scan errors first, then the count limit,
   then per-field validation. *)
let rec skip_space block i e =
  if i < e && is_space_code (Char.code (Bytes.unsafe_get block i)) then
    skip_space block (i + 1) e
  else i

let rec trim_space block i e =
  if e > i && is_space_code (Char.code (Bytes.unsafe_get block (e - 1))) then
    trim_space block i (e - 1)
  else e

let rec scan_str fields pos block blen =
  if !pos >= blen then `Ok
  else begin
    let le = find_lf block !pos blen in
    let lend =
      if le > !pos && Bytes.unsafe_get block (le - 1) = '\r' then le - 1 else le
    in
    let next = if le < blen then le + 1 else le in
    if lend = !pos then begin
      pos := next;
      scan_str fields pos block blen
    end
    else begin
      let c = find_colon block !pos lend in
      if c < 0 then `Error "header line missing colon"
      else begin
        let vs = skip_space block (c + 1) lend in
        let ve = trim_space block vs lend in
        fields :=
          ( Bytes.sub_string block !pos (c - !pos),
            Bytes.sub_string block vs (ve - vs) )
          :: !fields;
        pos := next;
        scan_str fields pos block blen
      end
    end
  end

let parse_headers_str (limits : Limits.t) (block : bytes) (blen : int) =
  assert (blen >= 0 && blen <= Bytes.length block);
  let fields = ref [] in
  let pos = ref 0 in
  match scan_str fields pos block blen with
  | `Error msg -> Stdlib.Error (Ax_types.Error.Malformed_request { message = msg })
  | `Ok ->
    let fs = List.rev !fields in
    if List.length fs > limits.max_header_count then
      Stdlib.Error (Ax_types.Error.Malformed_request { message = "too many headers" })
    else
      match Ax_types.Headers.of_list fs with
      | Error msg -> Stdlib.Error (Ax_types.Error.Malformed_request { message = msg })
      | Ok headers -> Stdlib.Ok headers

let rec scan_span fields pos block blen =
  if !pos >= blen then `Ok
  else begin
    let le = find_lf block !pos blen in
    let lend =
      if le > !pos && Bytes.unsafe_get block (le - 1) = '\r' then le - 1 else le
    in
    let next = if le < blen then le + 1 else le in
    if lend = !pos then begin
      pos := next;
      scan_span fields pos block blen
    end
    else begin
      let c = find_colon block !pos lend in
      if c < 0 then `Error "header line missing colon"
      else begin
        let vs = skip_space block (c + 1) lend in
        let ve = trim_space block vs lend in
        fields :=
          Ax_types.Headers.span_field block !pos (c - !pos) vs (ve - vs)
          :: !fields;
        pos := next;
        scan_span fields pos block blen
      end
    end
  end

let parse_headers (limits : Limits.t) (block : bytes) (blen : int) =
  assert (blen >= 0 && blen <= Bytes.length block);
  if blen > 32767 then parse_headers_str limits block blen
  else begin
  let fields = ref [] in
  let pos = ref 0 in
  match scan_span fields pos block blen with
  | `Error msg -> Stdlib.Error (Ax_types.Error.Malformed_request { message = msg })
  | `Ok ->
    let fs = List.rev !fields in
    if List.length fs > limits.max_header_count then
      Stdlib.Error (Ax_types.Error.Malformed_request { message = "too many headers" })
    else
      match Ax_types.Headers.of_fields fs with
      | Error msg -> Stdlib.Error (Ax_types.Error.Malformed_request { message = msg })
      | Ok headers -> Stdlib.Ok headers
  end

let create ?limits () = { limits = Option.value ~default:Limits.default limits; buf = None; finished = false }

let ensure_buf st =
  match st.buf with
  | Some b -> b
  | None ->
    let b = Buffer.create 64 in
    st.buf <- Some b;
    b

let buffered_feed st ~buf ~off ~len =
  let b = ensure_buf st in
  let prev = Buffer.length b in
  Buffer.add_subbytes b buf off len;
  let total = Buffer.length b in
  let bytes = Buffer.to_bytes b in
  match find_end bytes 0 (Bytes.length bytes) with
  | Need_more ->
    (match Limits.check_header_bytes st.limits total with
     | Some e -> (Error e, len)
     | None -> (Need_more_bytes st, len))
  | Bad message -> (Error (Ax_types.Error.Malformed_request { message }), len)
  | Found2 endpos ->
    (match Limits.check_header_bytes st.limits (endpos + 2) with
     | Some e -> (Error e, len)
     | None ->
       let block = Bytes.sub bytes 0 endpos in
       match parse_headers st.limits block endpos with
       | Error e -> (Error e, len)
       | Ok headers ->
         st.finished <- true;
         let consumed = max 0 (endpos + 2 - prev) in
         (Headers (headers, st), consumed))
  | Found4 endpos ->
    (match Limits.check_header_bytes st.limits (endpos + 4) with
     | Some e -> (Error e, len)
     | None ->
       let block = Bytes.sub bytes 0 endpos in
       match parse_headers st.limits block endpos with
       | Error e -> (Error e, len)
       | Ok headers ->
         st.finished <- true;
         let consumed = max 0 (endpos + 4 - prev) in
         (Headers (headers, st), consumed))

let feed st ~buf ~off ~len =
  assert (off >= 0 && len >= 0 && off + len <= Bytes.length buf);
  if st.finished then
    (Error (Ax_types.Error.Internal { message = "header parser already complete" }), 0)
  else begin
    let stop = off + len in
    let pair =
      (match st.buf with
    | Some _ -> buffered_feed st ~buf ~off ~len
    | None ->
      (* Fast path: the whole header block may already sit inside this slice.
         Scanning it directly avoids the accumulation buffer entirely; the
         parsed spans point into a fresh [Bytes.sub] copy, never into the
         caller's buffer. *)
      match find_end buf off stop with
      | Need_more ->
        ignore (ensure_buf st);
        buffered_feed st ~buf ~off ~len
      | Bad message -> (Error (Ax_types.Error.Malformed_request { message }), len)
      | Found2 e ->
        let hlen = e - off in
        (match Limits.check_header_bytes st.limits (hlen + 2) with
         | Some err -> (Error err, len)
         | None ->
           let block = Bytes.sub buf off hlen in
           match parse_headers st.limits block hlen with
           | Error err -> (Error err, len)
           | Ok headers ->
             st.finished <- true;
             (Headers (headers, st), hlen + 2))
      | Found4 e ->
        let hlen = e - off in
        (match Limits.check_header_bytes st.limits (hlen + 4) with
         | Some err -> (Error err, len)
         | None ->
           let block = Bytes.sub buf off hlen in
           match parse_headers st.limits block hlen with
           | Error err -> (Error err, len)
           | Ok headers ->
             st.finished <- true;
             (Headers (headers, st), hlen + 4))
      )
    in
    let _, consumed = pair in
    assert (consumed >= 0 && consumed <= len);
    pair
  end
