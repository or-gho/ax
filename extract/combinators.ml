let ( let* ) t f ctx =
  match t ctx with
  | Ok a -> f a ctx
  | Error e -> Error e
;;

let ( let+ ) t f ctx =
  match t ctx with
  | Ok a -> Ok (f a)
  | Error e -> Error e
;;

let ( and+ ) t1 t2 ctx =
  match t1 ctx, t2 ctx with
  | Ok a, Ok b -> Ok (a, b)
  | Error e, _ | _, Error e -> Error e
;;
