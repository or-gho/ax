type fixed =
  { data : string
  ; mutable taken : bool
  }

and stream =
  { pull : unit -> string option
  ; taken : bool Atomic.t
  }

type t =
  | Fixed of fixed
  | Stream of stream

let empty = Fixed { data = ""; taken = false }
let of_string s = Fixed { data = s; taken = false }
let of_bytes b = of_string (Bytes.to_string b)
let of_stream pull = Stream { pull; taken = Atomic.make false }

let of_seq s =
  let cur = ref (Some s) in
  of_stream (fun () ->
    match !cur with
    | None -> None
    | Some seq ->
      (match seq () with
       | Seq.Nil ->
         cur := None;
         None
       | Seq.Cons (h, t) ->
         cur := Some t;
         Some h))
;;

let is_stream = function
  | Fixed _ -> false
  | Stream _ -> true
;;

let take_stream = function
  | Fixed f -> if f.data = "" then Error `Empty else Error `Not_a_stream
  | Stream s -> if Atomic.exchange s.taken true then Error `Already_taken else Ok s.pull
;;

let length = function
  | Fixed f -> String.length f.data
  | Stream _ -> 0
;;

let is_empty = function
  | Fixed f -> String.length f.data = 0
  | Stream _ -> false
;;

let contents = function
  | Fixed f -> f.data
  | Stream _ -> ""
;;

let take = function
  | Fixed f ->
    if f.taken
    then None
    else if f.data = ""
    then Some f.data
    (* [empty] is a shared constant: never mark it taken, or every later
       [Body.empty] would report consumed. *)
    else (
      f.taken <- true;
      Some f.data)
  | Stream _ -> None
;;

let to_debug_string = function
  | Fixed f -> Printf.sprintf "Body.of_string (len=%d)" (String.length f.data)
  | Stream _ -> "Body.stream"
;;

let pp ppf t = Format.pp_print_string ppf (to_debug_string t)
