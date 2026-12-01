type t =
  | Get
  | Post
  | Put
  | Delete
  | Patch
  | Head
  | Options
  | Connect
  | Trace
  | Custom of string

let is_token_char c =
  (c >= 'a' && c <= 'z')
  || (c >= 'A' && c <= 'Z')
  || (c >= '0' && c <= '9')
  || String.contains "!#$%&'*+-.^_`|~" c
;;

let is_token s =
  let rec check i = i >= String.length s || (is_token_char s.[i] && check (i + 1)) in
  String.length s > 0 && check 0
;;

let custom s =
  assert (is_token s);
  Custom s
;;

let of_string s =
  match s with
  | "GET" -> Get
  | "POST" -> Post
  | "PUT" -> Put
  | "DELETE" -> Delete
  | "PATCH" -> Patch
  | "HEAD" -> Head
  | "OPTIONS" -> Options
  | "CONNECT" -> Connect
  | "TRACE" -> Trace
  | _ -> custom s
;;

let to_string = function
  | Get -> "GET"
  | Post -> "POST"
  | Put -> "PUT"
  | Delete -> "DELETE"
  | Patch -> "PATCH"
  | Head -> "HEAD"
  | Options -> "OPTIONS"
  | Connect -> "CONNECT"
  | Trace -> "TRACE"
  | Custom s -> s
;;

let pp ppf t = Format.pp_print_string ppf (to_string t)

let to_debug_string t =
  "Method."
  ^
  match t with
  | Custom s -> Printf.sprintf "Custom %S" s
  | _ -> to_string t
;;
