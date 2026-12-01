type t =
  { read_ms : int
  ; write_ms : int
  ; idle_ms : int
  }

let default = { read_ms = 5000; write_ms = 5000; idle_ms = 60000 }

let validate t =
  if t.read_ms <= 0
  then Error "read_ms must be positive"
  else if t.write_ms <= 0
  then Error "write_ms must be positive"
  else if t.idle_ms <= 0
  then Error "idle_ms must be positive"
  else Ok t
;;
