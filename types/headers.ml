external of_int16_sharp : int -> int16# @@ portable = "%int16#_of_int"
external int16_sharp_to_int : int16# -> int @@ portable = "%int_of_int16#"

(* Unboxed name/value span into a parser-owned [bytes] backing store.
   Materialization to [string] happens lazily in the accessors below.
   Fields are signed 16-bit: every span must satisfy [off + len <= 32767],
   which [span_field] asserts; parsers fall back to [Fstr] fields when the
   backing block exceeds that range. *)
type hspan = #{ noff : int16#; nlen : int16#; voff : int16#; vlen : int16# }

type field =
  | Fstr of string * string
  | Fspan of bytes * hspan

type t : value mod portable = { fields : field list }

let empty = { fields = [] }

let[@inline] [@zero_alloc] is_token_char c =
  (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9')
  || String.contains "!#$%&'*+-.^_`|~" c

let[@inline] [@zero_alloc] rec check_name i s = i >= String.length s || (is_token_char s.[i] && check_name (i + 1) s)
let[@inline] [@zero_alloc] valid_name s = String.length s > 0 && check_name 0 s

let[@inline] [@zero_alloc] rec check_value i s =
  i >= String.length s
  || ((let c = Char.code s.[i] in c = 9 || c >= 32 && c <> 127) && check_value (i + 1) s)
let[@inline] [@zero_alloc] valid_value s = check_value 0 s

(* Byte-level predicates mirror [is_token_char]/[check_value] exactly so span
   fields validate identically to their string counterparts. *)
let[@inline] [@zero_alloc] token_code_ok c =
  (c >= 97 && c <= 122) || (c >= 65 && c <= 90) || (c >= 48 && c <= 57)
  || c = 33 || c = 35 || c = 36 || c = 37 || c = 38 || c = 39 || c = 42
  || c = 43 || c = 45 || c = 46 || c = 94 || c = 95 || c = 96 || c = 124
  || c = 126

let[@inline] [@zero_alloc] value_code_ok c = c = 9 || (c >= 32 && c <> 127)

let[@inline] [@zero_alloc] check_name_slice b off len =
  assert (off >= 0 && len >= 0 && off + len <= Bytes.length b);
  if len <= 0 then false
  else begin
    let mutable i = 0 in
    while
      i < len && token_code_ok (Char.code (Bytes.unsafe_get b (off + i)))
    do
      i <- i + 1
    done;
    i = len
  end

let[@inline] [@zero_alloc] check_value_slice b off len =
  assert (off >= 0 && len >= 0 && off + len <= Bytes.length b);
  let mutable i = 0 in
  while i < len && value_code_ok (Char.code (Bytes.unsafe_get b (off + i))) do
    i <- i + 1
  done;
  i = len

let validate_name s = if valid_name s then Ok () else Error (Printf.sprintf "invalid header name %S" s)
let validate_value s = if valid_value s then Ok () else Error (Printf.sprintf "invalid header value %S" s)

let lower = String.lowercase_ascii

(* Case-insensitive equality without allocating: equivalent to
   [lower a = lower b] for ASCII header names. *)
let[@inline] [@zero_alloc] ci_eq_str a b =
  let n = String.length a in
  n = String.length b
  &&
  let mutable i = 0 in
  while i < n && Char.lowercase_ascii a.[i] = Char.lowercase_ascii b.[i] do
    i <- i + 1
  done;
  i = n

let[@inline] [@zero_alloc] ci_eq_bytes name b off len =
  String.length name = len
  &&
  let mutable i = 0 in
  while
    i < len
    && Char.lowercase_ascii name.[i]
       = Char.lowercase_ascii (Bytes.unsafe_get b (off + i))
  do
    i <- i + 1
  done;
  i = len

let name_of_field = function
  | Fstr (n, _) -> n
  | Fspan (b, #{ noff; nlen; _ }) ->
    Bytes.sub_string b (int16_sharp_to_int noff) (int16_sharp_to_int nlen)

let value_of_field = function
  | Fstr (_, v) -> v
  | Fspan (b, #{ voff; vlen; _ }) ->
    Bytes.sub_string b (int16_sharp_to_int voff) (int16_sharp_to_int vlen)

let[@inline] [@zero_alloc] field_name_eq field name =
  match field with
  | Fstr (n, _) -> ci_eq_str n name
  | Fspan (b, #{ noff; nlen; _ }) ->
    ci_eq_bytes name b (int16_sharp_to_int noff) (int16_sharp_to_int nlen)

(* Top-level recursions keep the hot accessors allocation-free: a [let rec]
   inside a function body would allocate a fresh closure on every call. *)
let rec find_value name = function
  | [] -> None
  | field :: rest ->
    if field_name_eq field name then Some (value_of_field field) else find_value name rest

let rec collect_values name = function
  | [] -> []
  | field :: rest ->
    if field_name_eq field name then
      value_of_field field :: collect_values name rest
    else collect_values name rest

let rec iter_fields f = function
  | [] -> ()
  | field :: rest ->
    f (name_of_field field) (value_of_field field);
    iter_fields f rest

let rec fold_fields f acc = function
  | [] -> acc
  | field :: rest -> fold_fields f (f acc (name_of_field field) (value_of_field field)) rest

let rec of_list_fields acc = function
  | [] -> Ok { fields = List.rev acc }
  | (n, v) :: rest ->
    (match validate_name n, validate_value v with
     | Ok (), Ok () -> of_list_fields (Fstr (n, v) :: acc) rest
     | Error e, _ | _, Error e -> Error e)

let of_list fields = of_list_fields [] fields

let span_field b noff nlen voff vlen =
  assert (noff >= 0 && nlen >= 0 && noff + nlen <= 32767);
  assert (voff >= 0 && vlen >= 0 && voff + vlen <= 32767);
  assert (noff + nlen <= Bytes.length b && voff + vlen <= Bytes.length b);
  Fspan
    ( b,
      #{ noff = of_int16_sharp noff;
         nlen = of_int16_sharp nlen;
         voff = of_int16_sharp voff;
         vlen = of_int16_sharp vlen } )

let check_field = function
  | Fstr (n, v) ->
    (match validate_name n, validate_value v with
     | Ok (), Ok () -> Ok ()
     | Error e, _ | _, Error e -> Error e)
  | Fspan (b, #{ noff; nlen; voff; vlen }) ->
    let no = int16_sharp_to_int noff
    and nl = int16_sharp_to_int nlen
    and vo = int16_sharp_to_int voff
    and vl = int16_sharp_to_int vlen in
    if not (check_name_slice b no nl) then
      Error (Printf.sprintf "invalid header name %S" (Bytes.sub_string b no nl))
    else if not (check_value_slice b vo vl) then
      Error (Printf.sprintf "invalid header value %S" (Bytes.sub_string b vo vl))
    else Ok ()

let rec check_fields = function
  | [] -> Ok ()
  | field :: rest ->
    (match check_field field with
     | Ok () -> check_fields rest
     | Error e -> Error e)

let of_fields fields =
  match check_fields fields with
  | Ok () -> Ok { fields }
  | Error e -> Error e

let of_list_exn fields =
  match of_list fields with
  | Ok h -> h
  | Error msg -> invalid_arg msg

let add n v t =
  match validate_name n, validate_value v with
  | Ok (), Ok () -> Ok { fields = t.fields @ [Fstr (n, v)] }
  | Error e, _ | _, Error e -> Error e

(* Both inputs are already validated by construction, so the merge is a
   single append with no re-validation. *)
let append t1 t2 =
  let fields = t1.fields @ t2.fields in
  assert (List.length fields = List.length t1.fields + List.length t2.fields);
  { fields }

let get t name = find_value name t.fields

let get_all t name = collect_values name t.fields

let[@zero_alloc] rec mem_field name = function
  | [] -> false
  | field :: rest -> field_name_eq field name || mem_field name rest

let mem t name = mem_field name t.fields

let iter f t = iter_fields f t.fields

let fold f acc t = fold_fields f acc t.fields

let length t = List.length t.fields

let to_debug_string t =
  "Headers.of_list ["
  ^ String.concat
      "; "
      (List.map
         (fun field -> Printf.sprintf "(%S, %S)" (name_of_field field) (value_of_field field))
         t.fields)
  ^ "]"
let pp ppf t = Format.pp_print_string ppf (to_debug_string t)
