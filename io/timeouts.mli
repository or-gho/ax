type t =
  { read_ms : int
  ; write_ms : int
  ; idle_ms : int
  }

val default : t
val validate : t -> (t, string) result
