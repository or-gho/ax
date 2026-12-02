type t =
  { limits : Limits.t
  ; mutable buf : Buffer.t
  ; mutable finished : bool
  }

type result =
  | Need_more_bytes of t
  | Headers of Ax_types.Headers.t * t
  | Error of Ax_types.Error.t

type fend =
  | Need_more
  | Bad of string
  | Found of int

let find_end b =
  let len = Buffer.length b in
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
        then Found i
        else if i + 1 < len
        then
          if Buffer.nth b (i + 1) = '\n' then go (i + 2) else Bad "bare CR in header block"
        else Need_more
      else if c = '\n'
      then Bad "bare LF in header block"
      else go (i + 1))
  in
  go 0
;;

(* Index of the first [c] in [s[i..endpos)], or [endpos] when absent.
   Callers establish [0 <= i <= endpos <= String.length s]. *)
let rec find_byte s i endpos c =
  if i >= endpos
  then i
  else if String.unsafe_get s i = c then i else find_byte s (i + 1) endpos c

(* Parses one header line span [ls,le) into a (name, value) pair;
   [None] when no colon is present. *)
let header_field s ls le =
  let c = find_byte s ls le ':' in
  if c >= le
  then None
  else
    let name = String.sub s ls (c - ls) in
    let value = String.trim (String.sub s (c + 1) (le - c - 1)) in
    Some (name, value)

(* Scans header lines directly over [s[0..endpos)) — the block excludes the
   terminating CRLFCRLF but intermediate line breaks are all CRLF (bare
   CR/LF is rejected by [find_end]). Equivalent to splitting on '\\n' and
   stripping a trailing '\\r' per line, without intermediate substrings.
   Returns fields reversed with their count. *)
let rec scan_lines s endpos ls fields count =
  if ls >= endpos
  then Ok (fields, count)
  else
    let nl = find_byte s ls endpos '\n' in
    let le =
      if nl > ls && String.unsafe_get s (nl - 1) = '\r' then nl - 1 else nl
    in
    if le <= ls
    then scan_lines s endpos (nl + 1) fields count
    else (
      match header_field s ls le with
      | None ->
        Error
          (Ax_types.Error.Malformed_request { message = "header line missing colon" })
      | Some field -> scan_lines s endpos (nl + 1) (field :: fields) (count + 1))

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
  { limits = Option.value ~default:Limits.default limits
  ; buf = Buffer.create 256
  ; finished = false
  }
;;

let feed st ~buf ~off ~len =
  assert (off >= 0 && len >= 0 && off + len <= Bytes.length buf);
  if st.finished
  then Error (Ax_types.Error.Internal { message = "header parser already complete" }), 0
  else (
    let prev = Buffer.length st.buf in
    Buffer.add_subbytes st.buf buf off len;
    let total = Buffer.length st.buf in
    match find_end st.buf with
    | Need_more ->
      (match Limits.check_header_bytes st.limits total with
       | Some e -> Error e, len
       | None -> Need_more_bytes st, len)
    | Bad message -> Error (Ax_types.Error.Malformed_request { message }), len
    | Found endpos ->
      (match Limits.check_header_bytes st.limits (endpos + 4) with
       | Some e -> Error e, len
       | None ->
         (* [Buffer.to_bytes] returns a fresh, never-mutated bytes; the
            unsafe alias is safe because [st.buf] is not read again once
            [finished] is set. *)
         let s = Bytes.unsafe_to_string (Buffer.to_bytes st.buf) in
         (match parse_headers st.limits s endpos with
          | Error e -> Error e, len
          | Ok headers ->
            st.finished <- true;
            let consumed = max 0 (endpos + 4 - prev) in
            Headers (headers, st), consumed)))
;;
