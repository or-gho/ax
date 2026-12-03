type fixed =
  { data : string
  ; mutable taken : bool
  }

and pull = unit -> (string option, string) result

and stream =
  { pull : pull
  ; content_length : int option
  ; taken : bool Atomic.t
  ; mutable done_ : bool
  }

type t =
  | Fixed of fixed
  | Stream of stream

let empty = Fixed { data = ""; taken = false }
let of_string s = Fixed { data = s; taken = false }
let of_bytes s = of_string s

let of_stream : ?content_length:int -> (unit -> (string option, string) result) -> t =
  fun ?content_length pull ->
  Stream { pull; content_length; taken = Atomic.make false; done_ = false }
;;

let of_seq s =
  let cur = ref (Some s) in
  of_stream (fun () ->
    match !cur with
    | None -> Ok None
    | Some seq ->
      (match seq () with
       | Seq.Nil ->
         cur := None;
         Ok None
       | Seq.Cons (h, t) ->
         cur := Some t;
         Ok (Some h)))
;;

let[@zero_alloc] is_stream = function
  | Fixed _ -> false
  | Stream _ -> true
;;

let take_stream = function
  | Fixed f -> if f.data = "" then Error `Empty else Error `Not_a_stream
  | Stream s -> if Atomic.exchange s.taken true then Error `Already_taken else Ok s.pull
;;

let[@zero_alloc] length = function
  | Fixed f -> String.length f.data
  | Stream s -> (match s.content_length with Some n -> n | None -> 0)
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

(* Pull the next non-empty chunk. [done_] caches the terminal state so
   repeated calls after EOF or an error keep returning [Ok None]. *)
let rec read_chunk = function
  | Fixed f ->
    if f.data = "" || f.taken
    then Ok None
    else (
      f.taken <- true;
      Ok (Some f.data))
  | Stream s ->
    if s.done_ || Atomic.get s.taken
    then Ok None
    else (
      match s.pull () with
      | Ok (Some "") -> read_chunk (Stream s)
      | Ok (Some chunk) -> Ok (Some chunk)
      | Ok None ->
        s.done_ <- true;
        Ok None
      | Error e ->
        s.done_ <- true;
        Error e)
;;

let iter_chunks f t =
  let rec loop () =
    match read_chunk t with
    | Ok (Some chunk) ->
      f chunk;
      loop ()
    | Ok None -> Ok ()
    | Error e -> Error e
  in
  loop ()
;;

let drain_to_string ~max_bytes t =
  if max_bytes < 0 then invalid_arg "Body.drain_to_string: max_bytes must be >= 0";
  let buf = Buffer.create (min max_bytes 4096) in
  let rec loop total =
    match read_chunk t with
    | Ok (Some chunk) ->
      let n = String.length chunk in
      if total + n > max_bytes
      then Error `Too_large
      else (
        Buffer.add_string buf chunk;
        loop (total + n))
    | Ok None -> Ok (Buffer.contents buf)
    | Error e -> Error (`Stream_error e)
  in
  loop 0
;;

let to_debug_string = function
  | Fixed f -> Printf.sprintf "Body.of_string (len=%d)" (String.length f.data)
  | Stream s ->
    Printf.sprintf
      "Body.stream%S"
      (match s.content_length with
       | Some n -> " (len=" ^ string_of_int n ^ ")"
       | None -> "")
;;

let pp ppf t = Format.pp_print_string ppf (to_debug_string t)
