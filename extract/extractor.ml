type error =
  | Missing_field of { source : string; name : string }
  | Invalid_format of {
      source : string;
      name : string;
      expected : string;
      raw : string;
    }
  | Body_too_large of { max_bytes : int; actual_bytes : int }
  | Malformed_json of string
  | Body_consumed of { source : string }

type 'a t = Core.Context.t -> ('a, error) result

let run t ctx = t ctx

let map f t ctx =
  match t ctx with
  | Ok v -> Ok (f v)
  | Error e -> Error e
