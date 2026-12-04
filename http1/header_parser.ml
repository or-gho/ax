type t =
  { limits : Limits.t
    (* [None] until a header block spans multiple feeds; the common
     single-slice case parses directly out of the input buffer. *)
  ; mutable buf : Buffer.t option
  ; mutable finished : bool
  }

type result =
  | Need_more_bytes of t
  | Headers of Ax_types.Headers.t * t
  | Error of Ax_types.Error.t

(* [Found (endpos, term_len)]: [endpos] is the index where the header
   fields end and [term_len] the terminator width — 4 for the usual
   CRLFCRLF, 2 when the block is empty (a lone CRLF empty line). *)
type fend =
  | Need_more
  | Bad of string
  | Found of int * int

(* A header section opening with CRLF is the empty-line terminator of an
   empty header block; position 0 (buffered) / [off] (fresh) is always
   the section start because the buffer only accumulates header bytes. *)
let find_end b =
  let len = Buffer.length b in
  if len >= 2 && Buffer.nth b 0 = '\r' && Buffer.nth b 1 = '\n'
  then Found (0, 2)
  else (
    let rec go i =
      if i >= len
      then Need_more
      else (
        let c = Buffer.nth b i in
        if c = '\r'
        then
          if
            i + 3 < len
            && Buffer.nth b (i + 1) = '\n'
            && Buffer.nth b (i + 2) = '\r'
            && Buffer.nth b (i + 3) = '\n'
          then Found (i, 4)
          else if i + 1 < len
          then
            if Buffer.nth b (i + 1) = '\n'
            then go (i + 2)
            else Bad "bare CR in header block"
          else Need_more
        else if c = '\n'
        then Bad "bare LF in header block"
        else go (i + 1))
    in
    go 0)
;;

(* Same scan as [find_end] but over the incoming slice [off,stop) of a
   bytes buffer; used on the unbuffered fast path where the whole header
   block seen so far lies inside the slice. *)
let find_end_slice b off stop =
  if
    off + 1 < stop && Bytes.unsafe_get b off = '\r' && Bytes.unsafe_get b (off + 1) = '\n'
  then Found (off, 2)
  else (
    let rec go i =
      if i >= stop
      then Need_more
      else (
        let c = Bytes.unsafe_get b i in
        if c = '\r'
        then
          if
            i + 3 < stop
            && Bytes.unsafe_get b (i + 1) = '\n'
            && Bytes.unsafe_get b (i + 2) = '\r'
            && Bytes.unsafe_get b (i + 3) = '\n'
          then Found (i, 4)
          else if i + 1 < stop
          then
            if Bytes.unsafe_get b (i + 1) = '\n'
            then go (i + 2)
            else Bad "bare CR in header block"
          else Need_more
        else if c = '\n'
        then Bad "bare LF in header block"
        else go (i + 1))
    in
    go off)
;;

(* Index of the first [c] in [s[i..endpos)], or [endpos] when absent.
   Callers establish [0 <= i <= endpos <= String.length s]. *)
let rec find_byte s i endpos c =
  if i >= endpos
  then i
  else if String.unsafe_get s i = c
  then i
  else find_byte s (i + 1) endpos c
;;

(* Parses one header line span [ls,le) into a (name, value) pair;
   [None] when no colon is present. *)
let header_field s ls le =
  let c = find_byte s ls le ':' in
  if c >= le
  then None
  else (
    let name = String.sub s ls (c - ls) in
    let value = String.trim (String.sub s (c + 1) (le - c - 1)) in
    Some (name, value))
;;

(* Scans header lines directly over [s[0..endpos)) — the block excludes the
   terminating CRLFCRLF but intermediate line breaks are all CRLF (bare
   CR/LF is rejected by [find_end]). Equivalent to splitting on '\\n' and
   stripping a trailing '\\r' per line, without intermediate substrings.
   Returns fields reversed with their count. *)
let rec scan_lines s endpos ls fields count =
  if ls >= endpos
  then Ok (fields, count)
  else (
    let nl = find_byte s ls endpos '\n' in
    let le = if nl > ls && String.unsafe_get s (nl - 1) = '\r' then nl - 1 else nl in
    if le <= ls
    then scan_lines s endpos (nl + 1) fields count
    else (
      match header_field s ls le with
      | None ->
        Error (Ax_types.Error.Malformed_request { message = "header line missing colon" })
      | Some field -> scan_lines s endpos (nl + 1) (field :: fields) (count + 1)))
;;

let parse_headers (limits : Limits.t) s endpos =
  if endpos = 0
  then Ok Ax_types.Headers.empty
  else (
    match scan_lines s endpos 0 [] 0 with
    | Error e -> Error e
    | Ok (fields, count) ->
      if count > limits.max_header_count
      then Error (Ax_types.Error.Malformed_request { message = "too many headers" })
      else (
        match Ax_types.Headers.of_list (List.rev fields) with
        | Ok headers -> Ok headers
        | Error msg -> Error (Ax_types.Error.Malformed_request { message = msg })))
;;

let create ?limits () =
  { limits = Option.value ~default:Limits.default limits; buf = None; finished = false }
;;

let feed_buffered st b ~buf ~off ~len =
  let prev = Buffer.length b in
  Buffer.add_subbytes b buf off len;
  let total = Buffer.length b in
  match find_end b with
  | Need_more ->
    (match Limits.check_header_bytes st.limits total with
     | Some e -> Error e, len
     | None -> Need_more_bytes st, len)
  | Bad message -> Error (Ax_types.Error.Malformed_request { message }), len
  | Found (endpos, term) ->
    (match Limits.check_header_bytes st.limits (endpos + term) with
     | Some e -> Error e, len
     | None ->
       (* [Buffer.to_bytes] returns a fresh, never-mutated bytes; the
          unsafe alias is safe because [st.buf] is not read again once
          [finished] is set. *)
       let s = Bytes.unsafe_to_string (Buffer.to_bytes b) in
       (match parse_headers st.limits s endpos with
        | Error e -> Error e, len
        | Ok headers ->
          st.finished <- true;
          let consumed = max 0 (endpos + term - prev) in
          Headers (headers, st), consumed))
;;

(* Unbuffered fast path: the whole header block seen so far lies inside
   the incoming slice, so it is scanned and parsed in place — no scratch
   buffer is allocated unless the block spans feeds. *)
let feed_fresh st ~buf ~off ~len =
  match find_end_slice buf off (off + len) with
  | Need_more ->
    let b = Buffer.create 256 in
    Buffer.add_subbytes b buf off len;
    st.buf <- Some b;
    (match Limits.check_header_bytes st.limits len with
     | Some e -> Error e, len
     | None -> Need_more_bytes st, len)
  | Bad message -> Error (Ax_types.Error.Malformed_request { message }), len
  | Found (i, term) ->
    let block_len = i - off in
    (match Limits.check_header_bytes st.limits (block_len + term) with
     | Some e -> Error e, len
     | None ->
       let s = Bytes.unsafe_to_string (Bytes.sub buf off block_len) in
       (match parse_headers st.limits s block_len with
        | Error e -> Error e, len
        | Ok headers ->
          st.finished <- true;
          Headers (headers, st), block_len + term))
;;

let feed st ~buf ~off ~len =
  assert (off >= 0 && len >= 0 && off + len <= Bytes.length buf);
  if st.finished
  then Error (Ax_types.Error.Internal { message = "header parser already complete" }), 0
  else (
    let pair =
      match st.buf with
      | Some b -> feed_buffered st b ~buf ~off ~len
      | None -> feed_fresh st ~buf ~off ~len
    in
    let _, consumed = pair in
    assert (consumed >= 0 && consumed <= len);
    pair)
;;
