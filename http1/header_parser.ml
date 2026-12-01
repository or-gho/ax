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
  let len = Bytes.length b in
  let rec go i =
    if i >= len
    then Need_more
    else (
      let c = Bytes.get b i in
      if c = '\r'
      then
        if
          i + 3 < len
          && Bytes.get b (i + 1) = '\n'
          && Bytes.get b (i + 2) = '\r'
          && Bytes.get b (i + 3) = '\n'
        then Found i
        else if i + 1 < len
        then
          if Bytes.get b (i + 1) = '\n' then go (i + 2) else Bad "bare CR in header block"
        else Need_more
      else if c = '\n'
      then Bad "bare LF in header block"
      else go (i + 1))
  in
  go 0
;;

let parse_headers (limits : Limits.t) block =
  let s = Bytes.to_string block in
  if String.length s = 0
  then Ok Ax_types.Headers.empty
  else (
    let fields = ref [] in
    let rec loop = function
      | [] -> Ok (List.rev !fields)
      | line :: rest ->
        let line =
          if String.length line > 0 && line.[String.length line - 1] = '\r'
          then String.sub line 0 (String.length line - 1)
          else line
        in
        if line = ""
        then loop rest
        else (
          match String.index_opt line ':' with
          | None ->
            Error
              (Ax_types.Error.Malformed_request { message = "header line missing colon" })
          | Some idx ->
            let name = String.sub line 0 idx in
            let value =
              String.trim (String.sub line (idx + 1) (String.length line - idx - 1))
            in
            fields := (name, value) :: !fields;
            loop rest)
    in
    match loop (String.split_on_char '\n' s) with
    | Error e -> Error e
    | Ok fields ->
      if List.length fields > limits.max_header_count
      then Error (Ax_types.Error.Malformed_request { message = "too many headers" })
      else (
        match Ax_types.Headers.of_list fields with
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
    let bytes = Buffer.to_bytes st.buf in
    match find_end bytes with
    | Need_more ->
      (match Limits.check_header_bytes st.limits total with
       | Some e -> Error e, len
       | None -> Need_more_bytes st, len)
    | Bad message -> Error (Ax_types.Error.Malformed_request { message }), len
    | Found endpos ->
      (match Limits.check_header_bytes st.limits (endpos + 4) with
       | Some e -> Error e, len
       | None ->
         let block = Bytes.sub bytes 0 endpos in
         (match parse_headers st.limits block with
          | Error e -> Error e, len
          | Ok headers ->
            st.finished <- true;
            let consumed = max 0 (endpos + 4 - prev) in
            Headers (headers, st), consumed)))
;;
