module Target = struct
  type t = { path : string; query : string }

  let make ~path ~query =
    assert (String.length path > 0 && path.[0] = '/');
    { path; query }

  let path t = t.path
  let query t = t.query
  let pp ppf t = Format.fprintf ppf "%s%s" t.path (if t.query = "" then "" else "?" ^ t.query)
  let to_debug_string t = Printf.sprintf "Target.make %S %S" t.path t.query
end

type t = { meth : Method.t; target : Target.t; version : Version.t; headers : Headers.t; body : Body.t }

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
