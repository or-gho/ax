type t = { fields : (string * string) list }

let empty = { fields = [] }

let is_token_char c =
  (c >= 'a' && c <= 'z')
  || (c >= 'A' && c <= 'Z')
  || (c >= '0' && c <= '9')
  || String.contains "!#$%&'*+-.^_`|~" c
;;

let rec check_name i s =
  i >= String.length s || (is_token_char s.[i] && check_name (i + 1) s)
;;

let valid_name s = String.length s > 0 && check_name 0 s

let rec check_value i s =
  i >= String.length s
  || ((let c = Char.code s.[i] in
       c = 9 || (c >= 32 && c <> 127))
      && check_value (i + 1) s)
;;

let valid_value s = check_value 0 s

let validate_name s =
  if valid_name s then Ok () else Error (Printf.sprintf "invalid header name %S" s)
;;

let validate_value s =
  if valid_value s then Ok () else Error (Printf.sprintf "invalid header value %S" s)
;;

let of_list fields =
  let rec go acc = function
    | [] -> Ok { fields = List.rev acc }
    | (n, v) :: rest ->
      (match validate_name n, validate_value v with
       | Ok (), Ok () -> go ((n, v) :: acc) rest
       | Error e, _ | _, Error e -> Error e)
  in
  go [] fields
;;

let of_list_exn fields =
  match of_list fields with
  | Ok h -> h
  | Error msg -> invalid_arg msg
;;

let add n v t =
  match validate_name n, validate_value v with
  | Ok (), Ok () -> Ok { fields = t.fields @ [ n, v ] }
  | Error e, _ | _, Error e -> Error e
;;

(* Both inputs are already validated by construction, so the merge is a
   single append with no re-validation. *)
let append t1 t2 =
  let fields = t1.fields @ t2.fields in
  assert (List.length fields = List.length t1.fields + List.length t2.fields);
  { fields }
;;

(* ASCII case-insensitive field-name equality. Allocation-free replacement
   for [lower n = lower name]: names are validated tokens, so folding only
   [A-Z] is exact. *)
let ci_equal a b =
  let n = String.length a in
  n = String.length b
  &&
  let rec go i =
    i >= n
    ||
    let ca = Char.code (String.unsafe_get a i) in
    let ca = if ca >= 65 && ca <= 90 then ca + 32 else ca in
    let cb = Char.code (String.unsafe_get b i) in
    let cb = if cb >= 65 && cb <= 90 then cb + 32 else cb in
    ca = cb && go (i + 1)
  in
  go 0
;;

let get t name =
  let rec find = function
    | [] -> None
    | (n, v) :: rest -> if ci_equal n name then Some v else find rest
  in
  find t.fields
;;

let get_all t name =
  List.filter_map (fun (n, v) -> if ci_equal n name then Some v else None) t.fields
;;

let mem t name = Option.is_some (get t name)
let iter f t = List.iter (fun (n, v) -> f n v) t.fields
let fold f acc t = List.fold_left (fun a (n, v) -> f a n v) acc t.fields
let to_list t = t.fields
let length t = List.length t.fields

let to_debug_string t =
  "Headers.of_list ["
  ^ String.concat "; " (List.map (fun (n, v) -> Printf.sprintf "(%S, %S)" n v) t.fields)
  ^ "]"
;;

let pp ppf t = Format.pp_print_string ppf (to_debug_string t)
