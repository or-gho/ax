module Target = struct
  type t =
    { path : string
    ; query : string
    }

  let make ?query path =
    assert (String.length path > 0 && path.[0] = '/');
    match query with
    | Some q -> { path; query = q }
    | None ->
      (match String.index_opt path '?' with
       | Some i ->
         let p = String.sub path 0 i in
         let q = String.sub path (i + 1) (String.length path - i - 1) in
         { path = p; query = q }
       | None -> { path; query = "" })
  ;;

  let path t = t.path
  let query t = t.query

  let pp ppf t =
    Format.fprintf ppf "%s%s" t.path (if t.query = "" then "" else "?" ^ t.query)
  ;;

  let to_debug_string t = Printf.sprintf "Target.make %S %S" t.path t.query
end

type t =
  { meth : Method.t
  ; target : Target.t
  ; version : Version.t
  ; headers : Headers.t
  ; body : Body.t
  }

let make meth target version headers body = { meth; target; version; headers; body }

let request meth ?query ?headers ?body path =
  make
    meth
    (Target.make ?query path)
    Version.Http11
    (match headers with
     | Some h -> h
     | None -> Headers.empty)
    (match body with
     | Some b -> b
     | None -> Body.empty)
;;

let get ?query ?headers ?body path = request Method.Get ?query ?headers ?body path
let post ?query ?headers ?body path = request Method.Post ?query ?headers ?body path
let put ?query ?headers ?body path = request Method.Put ?query ?headers ?body path
let delete ?query ?headers ?body path = request Method.Delete ?query ?headers ?body path
let patch ?query ?headers ?body path = request Method.Patch ?query ?headers ?body path
let head ?query ?headers ?body path = request Method.Head ?query ?headers ?body path
let options ?query ?headers ?body path = request Method.Options ?query ?headers ?body path
let method_ t = t.meth
let target t = t.target
let version t = t.version
let headers t = t.headers
let body t = t.body

let to_debug_string t =
  Printf.sprintf
    "Request.make %s %s %s %s %s"
    (Method.to_debug_string t.meth)
    (Target.to_debug_string t.target)
    (Version.to_debug_string t.version)
    (Headers.to_debug_string t.headers)
    (Body.to_debug_string t.body)
;;

let pp ppf t = Format.pp_print_string ppf (to_debug_string t)
