type segment =
  | Static of string
  | Param of string
  | Wildcard

type t =
  { source : string
  ; segments : segment list
  ; param_count : int
  }

(* Callers guarantee a leading ["/"]: equivalent to
   [String.split_on_char '/' s |> List.tl] — including empty segments for
   ["//"] and a trailing [""] for "/a/" — without materializing the
   leading empty field. *)
let split_path s =
  let n = String.length s in
  let rec go i acc =
    if i > n
    then List.rev acc
    else (
      let j =
        try String.index_from s i '/' with
        | Not_found -> n
      in
      go (j + 1) (String.sub s i (j - i) :: acc))
  in
  go 1 []
;;

let is_param_char c =
  (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') || c = '_'
;;

let compile source =
  if String.length source = 0 || source.[0] <> '/'
  then Error "pattern must start with '/'"
  else (
    let rec parse names acc = function
      | [] -> Ok (List.rev acc, names)
      | "*" :: rest ->
        if rest <> []
        then Error "`*` wildcard must be the last segment"
        else Ok (List.rev (Wildcard :: acc), names)
      | segment :: rest ->
        if String.length segment > 0 && segment.[0] = ':'
        then (
          let name = String.sub segment 1 (String.length segment - 1) in
          if name = "" || not (String.for_all is_param_char name)
          then Error (Printf.sprintf "invalid parameter name %S" name)
          else if List.mem name names
          then Error (Printf.sprintf "duplicate parameter name %S" name)
          else parse (name :: names) (Param name :: acc) rest)
        else parse names (Static segment :: acc) rest
    in
    match parse [] [] (split_path source) with
    | Error e -> Error e
    | Ok (segments, names) -> Ok { source; segments; param_count = List.length names })
;;

let rec match_segments acc pattern path =
  match pattern, path with
  | [], [] -> Some (List.rev acc)
  | Wildcard :: _, _ -> Some (List.rev acc)
  | Static expected :: rest, actual :: path_rest ->
    if expected = actual then match_segments acc rest path_rest else None
  | Param name :: rest, actual :: path_rest ->
    if actual <> "" then match_segments ((name, actual) :: acc) rest path_rest else None
  | _ -> None
;;

let match_path t path =
  if String.length path = 0 || path.[0] <> '/'
  then None
  else (
    match match_segments [] t.segments (split_path path) with
    | None -> None
    | Some captures ->
      let params =
        match Params.of_list captures with
        | Ok params -> params
        | Error _ -> assert false
      in
      assert (Params.length params = t.param_count);
      Some params)
;;

let to_debug_string t = t.source
let pp ppf t = Format.pp_print_string ppf t.source
let segments t = t.segments
