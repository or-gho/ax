external of_int16_sharp : int -> int16# @@ portable = "%int16#_of_int"
external int16_sharp_to_int : int16# -> int @@ portable = "%int_of_int16#"

module Target = struct
  (* Lazily materialized span into a parser-owned [bytes] backing store.
     Signed 16-bit fields: [span_field]-style airlock asserts
     [off + len <= 32767]; oversized regions use the [T] string form. *)
  type tspan = #{ off : int16#; len : int16# }
  type t : value mod portable = T of string * string | S of bytes * tspan * tspan

  let make ~path ~query =
    assert (String.length path > 0 && path.[0] = '/');
    T (path, query)

  let of_bytes b poff plen qoff qlen =
    assert (poff >= 0 && plen > 0 && poff + plen <= 32767);
    assert (qoff >= 0 && qlen >= 0 && qoff + qlen <= 32767);
    assert (poff + plen <= Bytes.length b && qoff + qlen <= Bytes.length b);
    assert (Bytes.unsafe_get b poff = '/');
    S
      ( b,
        #{ off = of_int16_sharp poff; len = of_int16_sharp plen },
        #{ off = of_int16_sharp qoff; len = of_int16_sharp qlen } )

  let path = function
    | T (p, _) -> p
    | S (b, #{ off; len }, _) ->
      Bytes.sub_string b (int16_sharp_to_int off) (int16_sharp_to_int len)

  let query = function
    | T (_, q) -> q
    | S (b, _, #{ off; len }) ->
      Bytes.sub_string b (int16_sharp_to_int off) (int16_sharp_to_int len)

  let pp ppf t =
    Format.fprintf ppf "%s%s" (path t) (if query t = "" then "" else "?" ^ query t)
  let to_debug_string t = Printf.sprintf "Target.make %S %S" (path t) (query t)
end

type t : value mod portable = { meth : Method.t; target : Target.t; version : Version.t; headers : Headers.t; body : Body.t }

let make meth target version headers body = { meth; target; version; headers; body }
let method_ t = t.meth
let target t = t.target
let version t = t.version
let headers t = t.headers
let body t = t.body

let to_debug_string t =
  Printf.sprintf "Request.make %s %s %s %s %s"
    (Method.to_debug_string t.meth) (Target.to_debug_string t.target)
    (Version.to_debug_string t.version) (Headers.to_debug_string t.headers) (Body.to_debug_string t.body)
let pp ppf t = Format.pp_print_string ppf (to_debug_string t)
