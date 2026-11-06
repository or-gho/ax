let hex_val c =
  if c >= '0' && c <= '9' then Some (Char.code c - Char.code '0')
  else if c >= 'a' && c <= 'f' then Some (Char.code c - Char.code 'a' + 10)
  else if c >= 'A' && c <= 'F' then Some (Char.code c - Char.code 'A' + 10)
  else None

let decode s =
  let n = String.length s in
  let buf = Buffer.create n in
  let i = ref 0 in
  let bad = ref false in
  while !i < n && not !bad do
    match s.[!i] with
    | '+' ->
      Buffer.add_char buf ' ';
      incr i
    | '%' ->
      if !i + 2 >= n then bad := true
      else
        (match hex_val s.[!i + 1], hex_val s.[!i + 2] with
         | Some hi, Some lo ->
           Buffer.add_char buf (Char.chr (hi * 16 + lo));
           i := !i + 3
         | _ -> bad := true)
    | c ->
      Buffer.add_char buf c;
      incr i
  done;
  if !bad then Error s else Ok (Buffer.contents buf)

let split_pair part =
  match String.index_opt part '=' with
  | None -> (part, "")
  | Some i ->
    ( String.sub part 0 i,
      String.sub part (i + 1) (String.length part - i - 1) )

let pairs ctx =
  let query =
    Ax_types.Request.Target.query
      (Ax_types.Request.target (Core.Context.request ctx))
  in
  let parts =
    if query = "" then [] else String.split_on_char '&' query
  in
  let acc = ref [] in
  let err = ref None in
  List.iter
    (fun part ->
      match !err with
      | Some _ -> ()
      | None ->
        let raw_k, raw_v = split_pair part in
        match decode raw_k, decode raw_v with
        | Ok k, Ok v -> acc := (k, v) :: !acc
        | _ ->
          err :=
            Some
              (Extractor.Invalid_format
                 {
                   source = "query";
                   name = raw_k;
                   expected = "percent-encoded";
                   raw = part;
                 }))
    parts;
  match !err with
  | Some e -> Error e
  | None -> Ok (List.rev !acc)

let find name ps =
  match List.find_opt (fun (k, _) -> k = name) ps with
  | Some (_, v) -> Some v
  | None -> None

let string name ctx =
  match pairs ctx with
  | Error e -> Error e
  | Ok ps ->
    match find name ps with
    | Some v -> Ok v
    | None ->
      Error (Extractor.Missing_field { source = "query"; name })

let string_opt name ctx =
  match pairs ctx with
  | Error e -> Error e
  | Ok ps -> Ok (find name ps)

let parse_int name raw =
  match (try Ok (int_of_string raw) with _ -> Error ()) with
  | Ok n -> Ok n
  | Error () ->
    Error
      (Extractor.Invalid_format
         { source = "query"; name; expected = "int"; raw })

let int name ctx =
  match string name ctx with
  | Error e -> Error e
  | Ok raw -> parse_int name raw
