type t = Fixed of string * bool Atomic.t | Stream of (unit -> string option) * bool Atomic.t

let empty = Fixed ("", Atomic.make false)
let of_bytes s = Fixed (s, Atomic.make false)
let of_string = of_bytes

let of_stream pull = Stream (pull, Atomic.make false)

let of_seq s =
  let cur = ref (Some s) in
  of_stream (fun () ->
      match !cur with
      | None -> None
      | Some seq -> (
        match seq () with
        | Seq.Nil ->
          cur := None;
          None
        | Seq.Cons (h, t) ->
          cur := Some t;
          Some h))

let[@zero_alloc] is_stream = function Fixed _ -> false | Stream _ -> true

let take_stream = function
  | Fixed (data, _) -> if data = "" then Error `Empty else Error `Not_a_stream
  | Stream (pull, taken) ->
    if Atomic.exchange taken true then Error `Already_taken else Ok pull

let[@zero_alloc] length = function Fixed (data, _) -> String.length data | Stream _ -> 0

let is_empty = function
  | Fixed (data, _) -> String.length data = 0
  | Stream _ -> false

let contents = function Fixed (data, _) -> data | Stream _ -> ""

let take = function
  | Fixed (data, taken) ->
    if data = "" then Some data
    (* [empty] is a shared constant: never mark it taken, or every later
       [Body.empty] would report consumed. *)
    else if Atomic.compare_and_set taken false true then Some data
    else None
  | Stream _ -> None

let to_debug_string = function
  | Fixed (data, _) -> Printf.sprintf "Body.of_string (len=%d)" (String.length data)
  | Stream _ -> "Body.stream"

let pp ppf t = Format.pp_print_string ppf (to_debug_string t)
