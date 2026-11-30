type t = Handler.t -> Handler.t

let chain middlewares handler =
  List.fold_right (fun mw acc -> mw acc) middlewares handler
