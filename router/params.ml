type t : value mod portable = { fields : (string * string) list }

let empty = { fields = [] }

let of_list fields =
  let rec check seen = function
    | [] -> Ok ()
    | (name, _) :: rest ->
      if List.mem name seen then Error (Printf.sprintf "duplicate parameter %S" name)
      else check (name :: seen) rest
  in
  match check [] fields with
  | Ok () -> Ok { fields }
  | Error e -> Error e

let get t name = List.assoc_opt name t.fields
let to_list t = t.fields
let iter f t = List.iter (fun (name, value) -> f name value) t.fields
let length t = List.length t.fields

let to_debug_string t =
  "Params.of_list ["
  ^ String.concat "; "
      (List.map (fun (name, value) -> Printf.sprintf "(%S, %S)" name value) t.fields)
  ^ "]"

let pp ppf t = Format.pp_print_string ppf (to_debug_string t)
