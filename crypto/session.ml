(* Canonical session map: sorted association list, unique keys, last write
   wins. Sorting keeps the signed frame deterministic. *)
type t = (string * string) list

type slot =
  { mutable current : t
  ; mutable dirty : bool
  }

let empty = []
let get k t = List.assoc_opt k t

let set k v t =
  let rest = List.filter (fun (k2, _) -> k2 <> k) t in
  let rec go acc = function
    | [] -> List.rev_append acc [ k, v ]
    | ((k2, _) as p) :: tl ->
      if k2 > k then List.rev_append acc ((k, v) :: p :: tl) else go (p :: acc) tl
  in
  go [] rest
;;

let remove k t = List.filter (fun (k2, _) -> k2 <> k) t
let to_list t = t

(* ---------- binary frame codec ---------- *)

let frame_encode t =
  let b = Buffer.create 64 in
  List.iter
    (fun (k, v) ->
       Buffer.add_string b (string_of_int (String.length k));
       Buffer.add_char b ':';
       Buffer.add_string b k;
       Buffer.add_string b (string_of_int (String.length v));
       Buffer.add_char b ':';
       Buffer.add_string b v)
    t;
  Buffer.contents b
;;

let hex_digit c =
  if c >= '0' && c <= '9'
  then Char.code c - Char.code '0'
  else if c >= 'a' && c <= 'f'
  then Char.code c - Char.code 'a' + 10
  else if c >= 'A' && c <= 'F'
  then Char.code c - Char.code 'A' + 10
  else -1
;;

let hex_encode s =
  let b = Buffer.create (2 * String.length s) in
  String.iter (fun c -> Buffer.add_string b (Printf.sprintf "%02x" (Char.code c))) s;
  Buffer.contents b
;;

let hex_decode s =
  let n = String.length s in
  if n mod 2 <> 0
  then None
  else (
    let b = Buffer.create (n / 2) in
    let ok = ref true in
    let i = ref 0 in
    while !ok && !i < n do
      let hi = hex_digit s.[!i]
      and lo = hex_digit s.[!i + 1] in
      if hi < 0 || lo < 0
      then ok := false
      else (
        Buffer.add_char b (Char.chr ((hi * 16) + lo));
        i := !i + 2)
    done;
    if !ok then Some (Buffer.contents b) else None)
;;

(* Parses "<klen>:<key><vlen>:<val>..." requiring exact consumption. *)
let frame_decode s =
  let n = String.length s in
  let pos = ref 0 in
  let read_int () =
    let start = !pos in
    while !pos < n && s.[!pos] >= '0' && s.[!pos] <= '9' do
      incr pos
    done;
    let digits = !pos - start in
    if digits = 0 || digits > 9 || !pos >= n || s.[!pos] <> ':'
    then None
    else (
      incr pos;
      Some (int_of_string (String.sub s start digits)))
  in
  let read_bytes len =
    if len < 0 || !pos + len > n
    then None
    else (
      let v = String.sub s !pos len in
      pos := !pos + len;
      Some v)
  in
  let read_field () =
    match read_int () with
    | None -> None
    | Some klen ->
      (match read_bytes klen with
       | None -> None
       | Some k ->
         (match read_int () with
          | None -> None
          | Some vlen ->
            (match read_bytes vlen with
             | None -> None
             | Some v -> Some (k, v))))
  in
  let rec parse acc =
    if !pos = n
    then Some (List.rev acc)
    else (
      match read_field () with
      | None -> None
      | Some kv -> parse (kv :: acc))
  in
  match parse [] with
  | Some pairs -> Some (List.fold_left (fun acc (k, v) -> set k v acc) empty pairs)
  | None -> None
;;

(* ---------- cookie plumbing ---------- *)

let trim s =
  let is_ws c = c = ' ' || c = '\t' in
  let b = ref 0
  and e = ref (String.length s) in
  while !b < !e && is_ws s.[!b] do
    incr b
  done;
  while !e > !b && is_ws s.[!e - 1] do
    decr e
  done;
  String.sub s !b (!e - !b)
;;

let parse_cookie_header value =
  let parts = if value = "" then [] else String.split_on_char ';' value in
  List.filter_map
    (fun part ->
       let part = trim part in
       match String.index_opt part '=' with
       | None -> None
       | Some i ->
         Some
           ( trim (String.sub part 0 i)
           , trim (String.sub part (i + 1) (String.length part - i - 1)) ))
    parts
;;

let find_cookie_value name req =
  let headers = Ax.Request.headers req in
  let rec scan = function
    | [] -> None
    | h :: tl ->
      (match List.find_opt (fun (k, _) -> k = name) (parse_cookie_header h) with
       | Some (_, v) -> Some v
       | None -> scan tl)
  in
  scan (Ax.Headers.get_all headers "cookie")
;;

let decode_signed ~secret ~cookie_name req =
  match find_cookie_value cookie_name req with
  | None -> None
  | Some signed ->
    (match Signed_cookie.verify secret signed with
     | None -> None
     | Some hex ->
       (match hex_decode hex with
        | None -> None
        | Some frame -> frame_decode frame))
;;

(* ---------- public API ---------- *)

let read ~secret ?(cookie_name = "ax_session") req =
  match decode_signed ~secret ~cookie_name req with
  | Some t -> t
  | None -> empty
;;

let load ~secret ?cookie_name ctx = read ~secret ?cookie_name (Ax.Context.request ctx)

let clear ?(cookie_name = "ax_session") ?path ?domain resp =
  Ax.Response.clear_cookie ?path ?domain cookie_name resp
;;

let commit ~secret ?(cookie_name = "ax_session") ?path ?max_age ?secure ?same_site t resp =
  if t = empty
  then clear ~cookie_name ?path resp
  else (
    let frame = frame_encode t in
    let payload = Signed_cookie.sign secret (hex_encode frame) in
    let cookie =
      Ax.Cookie.session ?path ?max_age ?secure ?same_site cookie_name payload
    in
    Ax.Response.with_cookie cookie resp)
;;

(* ---------- context-slot middleware ---------- *)

let session_key : slot Atomic.t Ax.Context.key = Ax.Context.create_key "ax_crypto.session"

let middleware
      ~secret
      ?(cookie_name = "ax_session")
      ?path
      ?max_age
      ?secure
      ?same_site
      ()
      next
      ctx
  =
  let current = read ~secret ~cookie_name (Ax.Context.request ctx) in
  let slot = Atomic.make { current; dirty = false } in
  let ctx' = Ax.Context.set ctx session_key slot in
  let resp = next ctx' in
  let s = Atomic.get slot in
  if s.dirty
  then commit ~secret ~cookie_name ?path ?max_age ?secure ?same_site s.current resp
  else resp
;;

let from_context ctx =
  match Ax.Context.get ctx session_key with
  | Some slot -> (Atomic.get slot).current
  | None -> empty
;;

let update_context f ctx =
  match Ax.Context.get ctx session_key with
  | Some slot ->
    let s = Atomic.get slot in
    s.current <- f s.current;
    s.dirty <- true
  | None -> ()
;;
