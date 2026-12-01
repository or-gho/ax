type t = { mutable running : bool }

let create () = { running = false }

let run t =
  t.running <- false;
  Ok ()
;;
