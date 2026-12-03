(* Shared percent-decoding and name=value pair parsing for the query-string
   and cookie extractors. Internal to this library: not re-exported by
   [Extract]. *)

let hex_val c =
  if c >= '0' && c <= '9'
  then Some (Char.code c - Char.code '0')
  else if c >= 'a' && c <= 'f'
  then Some (Char.code c - Char.code 'a' + 10)
  else if c >= 'A' && c <= 'F'
  then Some (Char.code c - Char.code 'A' + 10)
  else None
;;

let decode ?(plus_as_space = false) s =
  (* Fast path: input without escapes decodes to itself, skipping the
     buffer round-trip entirely. *)
  if (not (String.contains s '%')) && ((not plus_as_space) || not (String.contains s '+'))
  then Ok s
  else (
    let n = String.length s in
    let buf = Buffer.create n in
    let i = ref 0 in
    let bad = ref false in
    while !i < n && not !bad do
      match s.[!i] with
      | '+' when plus_as_space ->
        Buffer.add_char buf ' ';
        incr i
      | '%' ->
        if !i + 2 >= n
        then bad := true
        else (
          match hex_val s.[!i + 1], hex_val s.[!i + 2] with
          | Some hi, Some lo ->
            Buffer.add_char buf (Char.chr ((hi * 16) + lo));
            i := !i + 3
          | _ -> bad := true)
      | c ->
        Buffer.add_char buf c;
        incr i
    done;
    if !bad then Error s else Ok (Buffer.contents buf))
;;

(* Trims the optional whitespace (SP / HTAB) allowed around cookie pairs. *)
let trim s =
  let is_ws c = c = ' ' || c = '\t' in
  let b = ref 0
  and e = ref (String.length s) in
  while !b < !e && is_ws s.[!b] do
    incr b
  done;
  while !e > !b && is_ws s.[!e - 1] do
    decr e
  done;
  if !b = 0 && !e = String.length s then s else String.sub s !b (!e - !b)
;;

let split_pair ?(trim = Fun.id) part =
  match String.index_opt part '=' with
  | None -> trim part, ""
  | Some i ->
    ( trim (String.sub part 0 i)
    , trim (String.sub part (i + 1) (String.length part - i - 1)) )
;;

let find name ps =
  match List.find_opt (fun (k, _) -> k = name) ps with
  | Some (_, v) -> Some v
  | None -> None
;;

let parse_pairs ~source ~sep ~plus_as_space ~trim ~skip_empty raw =
  let parts =
    if raw = ""
    then []
    else (
      match String.index_opt raw sep with
      | None -> [ raw ]
      | Some _ -> String.split_on_char sep raw)
  in
  let acc = ref [] in
  let err = ref None in
  List.iter
    (fun part ->
       match !err with
       | Some _ -> ()
       | None ->
         if skip_empty && trim part = ""
         then ()
         else (
           let raw_k, raw_v = split_pair ~trim part in
           match decode ~plus_as_space raw_k, decode ~plus_as_space raw_v with
           | Ok k, Ok v -> acc := (k, v) :: !acc
           | _ ->
             err
             := Some
                  (Extractor.Invalid_format
                     { source; name = raw_k; expected = "percent-encoded"; raw = part })))
    parts;
  match !err with
  | Some e -> Error e
  | None -> Ok (List.rev !acc)
;;

(* Strips ";param=value" suffixes from a Content-Type header value,
   leaving the media type (still untrimmed/un-cased). *)
let strip_media_params s =
  match String.index_opt s ';' with
  | Some i -> String.sub s 0 i
  | None -> s
;;

let parse_int ~source name raw =
  match
    try Ok (int_of_string raw) with
    | _ -> Error ()
  with
  | Ok n -> Ok n
  | Error () -> Error (Extractor.Invalid_format { source; name; expected = "int"; raw })
;;

let parse_int_opt ~source name = function
  | None -> Ok None
  | Some raw ->
    (match parse_int ~source name raw with
     | Ok n -> Ok (Some n)
     | Error e -> Error e)
;;
