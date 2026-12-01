type error =
  | Missing_field of
      { source : string
      ; name : string
      }
  | Invalid_format of
      { source : string
      ; name : string
      ; expected : string
      ; raw : string
      }
  | Body_too_large of
      { max_bytes : int
      ; actual_bytes : int
      }
  | Malformed_json of string
  | Body_consumed of { source : string }

type 'a t = Ax_core.Context.t -> ('a, error) result

let run t ctx = t ctx

let truncate s =
  let n = String.length s in
  if n <= 120 then s else String.sub s 0 117 ^ "..."
;;

let to_string = function
  | Missing_field { source; name } -> Printf.sprintf "%s: missing field %S" source name
  | Invalid_format { source; name; expected; raw } ->
    Printf.sprintf
      "%s: invalid field %S (expected %s, got %S)"
      source
      name
      expected
      (truncate raw)
  | Body_too_large { max_bytes; actual_bytes } ->
    Printf.sprintf "body too large: %d bytes exceeds limit of %d" actual_bytes max_bytes
  | Malformed_json msg -> "malformed json: " ^ truncate msg
  | Body_consumed { source } -> Printf.sprintf "%s body already consumed" source
;;

let pp ppf e = Format.pp_print_string ppf (to_string e)
