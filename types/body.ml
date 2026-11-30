type t : value mod portable contended = { data : string; taken : bool Atomic.t }

let empty = { data = ""; taken = Atomic.make false }
let of_bytes s = { data = s; taken = Atomic.make false }
let of_string = of_bytes
let length b = String.length b.data
let is_empty b = length b = 0

let contents b = b.data

let take b =
  if b.data = "" then Some b.data
  (* [empty] is a shared constant: never mark it taken, or every later
     [Body.empty] would report consumed. *)
  else if Atomic.compare_and_set b.taken false true then Some b.data
  else None

let to_debug_string b = Printf.sprintf "Body.of_bytes (len=%d)" (length b)
let pp ppf b = Format.pp_print_string ppf (to_debug_string b)
