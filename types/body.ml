type t = { data : string; mutable taken : bool }

let empty = { data = ""; taken = false }
let of_string s = { data = s; taken = false }
let of_bytes b = of_string (Bytes.to_string b)
let length b = String.length b.data
let is_empty b = length b = 0

let contents b = b.data

let take b =
  if b.taken then None
  else if b.data = "" then Some b.data
  (* [empty] is a shared constant: never mark it taken, or every later
     [Body.empty] would report consumed. *)
  else begin b.taken <- true; Some b.data end

let to_debug_string b = Printf.sprintf "Body.of_string (len=%d)" (length b)
let pp ppf b = Format.pp_print_string ppf (to_debug_string b)
