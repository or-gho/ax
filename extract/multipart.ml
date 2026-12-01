type file =
  { field_name : string
  ; filename : string
  ; content_type : string
  ; data : string
  }

type t =
  { fields : (string * string) list
  ; files : file list
  }

type limits =
  { max_parts : int
  ; max_field_bytes : int
  ; max_file_bytes : int
  ; max_total_bytes : int
  }

let find_sub s sub from =
  let n = String.length s
  and m = String.length sub in
  let rec go i =
    if i + m > n then -1 else if String.sub s i m = sub then i else go (i + 1)
  in
  go from
;;

let starts_with s p =
  String.length s >= String.length p && String.sub s 0 (String.length p) = p
;;

let strip_prefix s p =
  if starts_with s p
  then String.sub s (String.length p) (String.length s - String.length p)
  else s
;;

let strip_suffix s suf =
  let n = String.length s
  and m = String.length suf in
  if n >= m && String.sub s (n - m) m = suf then String.sub s 0 (n - m) else s
;;

let lower s = String.lowercase_ascii s

(* [name="value"] or [name=value] parameter inside a header value; quoted
   form wins, bare token runs to [';'], space, or end. Matches must sit at
   a parameter boundary (start, [';'], or whitespace) so [name=] cannot
   match inside [filename=]. *)
let header_param ~name ~value =
  let lv = lower value in
  let lname = lower name in
  let at_boundary i =
    i = 0
    ||
    let c = value.[i - 1] in
    c = ';' || c = ' ' || c = '\t'
  in
  let rec find needle from =
    match find_sub lv needle from with
    | -1 -> None
    | i -> if at_boundary i then Some i else find needle (i + 1)
  in
  let quoted = lname ^ "=\"" in
  match find quoted 0 with
  | Some i ->
    let start = i + String.length quoted in
    (match find_sub value "\"" start with
     | j when j >= 0 -> Some (String.sub value start (j - start))
     | _ -> None)
  | None ->
    let bare = lname ^ "=" in
    (match find bare 0 with
     | Some i ->
       let start = i + String.length bare in
       let rec finish j =
         if j >= String.length value || value.[j] = ';' || value.[j] = ' '
         then j
         else finish (j + 1)
       in
       let stop = finish start in
       let v = String.trim (String.sub value start (stop - start)) in
       if v = "" then None else Some v
     | None -> None)
;;

let content_type = "multipart/form-data"

let default_limits =
  { max_parts = 64
  ; max_field_bytes = 65_536
  ; max_file_bytes = 8_388_608
  ; max_total_bytes = 10_485_760
  }
;;

(* Header line lookup inside a part head: matches [name:] case-insensitively,
   returns the trimmed value from the original-case line. *)
let header_value name head =
  let prefix = name ^ ":" in
  let rec go = function
    | [] -> None
    | l :: rest ->
      let t = String.trim l in
      let lt = lower t in
      if starts_with lt prefix
      then
        Some
          (String.trim
             (String.sub
                t
                (String.length prefix)
                (String.length t - String.length prefix)))
      else go rest
  in
  go (String.split_on_char '\n' head)
;;

type part =
  | P_field of string * string
  | P_file of file
  | P_error of Extractor.error

let invalid ~name ~expected ~raw =
  Extractor.Invalid_format { source = "multipart"; name; expected; raw }
;;

let parse_part limits seg =
  let seg = strip_prefix seg "\r\n" in
  match find_sub seg "\r\n\r\n" 0 with
  | -1 -> P_error (invalid ~name:"part" ~expected:"headers\r\n\r\nbody" ~raw:seg)
  | h ->
    let head = String.sub seg 0 h in
    let data = strip_suffix (String.sub seg (h + 4) (String.length seg - h - 4)) "\r\n" in
    (match header_value "content-disposition" head with
     | None ->
       P_error
         (invalid ~name:"content-disposition" ~expected:"form-data; name=..." ~raw:head)
     | Some disp ->
       (match header_param ~name:"name" ~value:disp with
        | None -> P_error (invalid ~name:"name" ~expected:"form-data name" ~raw:disp)
        | Some field_name ->
          (match header_param ~name:"filename" ~value:disp with
           | Some filename ->
             let ct =
               Option.value
                 (header_value "content-type" head)
                 ~default:"application/octet-stream"
             in
             if String.length data > limits.max_file_bytes
             then
               P_error
                 (Extractor.Body_too_large
                    { max_bytes = limits.max_file_bytes
                    ; actual_bytes = String.length data
                    })
             else P_file { field_name; filename; content_type = ct; data }
           | None ->
             if String.length data > limits.max_field_bytes
             then
               P_error
                 (Extractor.Body_too_large
                    { max_bytes = limits.max_field_bytes
                    ; actual_bytes = String.length data
                    })
             else P_field (field_name, data))))
;;

let too_many_parts limits =
  invalid ~name:"parts" ~expected:("<= " ^ string_of_int limits.max_parts) ~raw:""
;;

let parse_segments limits delim body first =
  let dlen = String.length delim in
  let total = String.length body in
  let rec loop pos fields files nparts =
    match find_sub body delim pos with
    | -1 -> Error (invalid ~name:"body" ~expected:"closing --boundary--" ~raw:body)
    | j ->
      let seg = String.sub body pos (j - pos) in
      (match parse_part limits seg with
       | P_error e -> Error e
       | P_field (n, v) ->
         if nparts >= limits.max_parts
         then Error (too_many_parts limits)
         else step j ((n, v) :: fields) files (nparts + 1)
       | P_file f ->
         if nparts >= limits.max_parts
         then Error (too_many_parts limits)
         else step j fields (f :: files) (nparts + 1))
  and step j fields files nparts =
    (* After each [--boundary] delimiter, a trailing [--] closes the body;
       anything else starts the next part. *)
    let after = j + dlen in
    if after + 2 <= total && starts_with (String.sub body after 2) "--"
    then Ok { fields = List.rev fields; files = List.rev files }
    else loop after fields files nparts
  in
  loop (first + dlen) [] [] 0
;;

let parse limits ~boundary ~body =
  let total = String.length body in
  if total > limits.max_total_bytes
  then
    Error
      (Extractor.Body_too_large
         { max_bytes = limits.max_total_bytes; actual_bytes = total })
  else (
    let delim = "--" ^ boundary in
    match find_sub body delim 0 with
    | -1 -> Error (invalid ~name:"boundary" ~expected:("--" ^ boundary) ~raw:body)
    | first -> parse_segments limits delim body first)
;;

let field name t = List.assoc_opt name t.fields
let file name t = List.find_opt (fun f -> f.field_name = name) t.files

let boundary_of headers =
  match Ax_types.Headers.get headers "content-type" with
  | None ->
    Error (Extractor.Missing_field { source = "multipart"; name = "content-type" })
  | Some ct ->
    let base =
      match String.index_opt ct ';' with
      | Some i -> String.sub ct 0 i
      | None -> ct
    in
    if String.trim (lower base) <> content_type
    then
      Error
        (Extractor.Invalid_format
           { source = "multipart"
           ; name = "content-type"
           ; expected = content_type
           ; raw = String.trim base
           })
    else (
      match header_param ~name:"boundary" ~value:ct with
      | Some b when b <> "" -> Ok b
      | _ ->
        Error
          (Extractor.Invalid_format
             { source = "multipart"
             ; name = "boundary"
             ; expected = "boundary parameter"
             ; raw = ct
             }))
;;

let extract ?limits ctx =
  let headers = Ax_types.Request.headers (Ax_core.Context.request ctx) in
  match boundary_of headers with
  | Error e -> Error e
  | Ok boundary ->
    let l = Option.value limits ~default:default_limits in
    let body = Ax_types.Request.body (Ax_core.Context.request ctx) in
    parse l ~boundary ~body:(Ax_types.Body.contents body)
;;

let multipart ctx = extract ctx
let multipart_limited limits ctx = extract ~limits ctx
