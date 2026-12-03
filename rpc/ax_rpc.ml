module StringMap = Map.Make (String)

type 'a codec =
  { encode : 'a -> string
  ; decode : string -> ('a, string) result
  }

let unit =
  { encode = (fun () -> "")
  ; decode =
      (fun s ->
        if s = "" || s = "null"
        then Ok ()
        else Error ("expected unit payload, got " ^ String.escaped s))
  }
;;

let string = { encode = Fun.id; decode = (fun s -> Ok s) }

let int =
  { encode = string_of_int
  ; decode =
      (fun s ->
        match int_of_string_opt s with
        | Some n -> Ok n
        | None -> Error ("invalid integer " ^ String.escaped s))
  }
;;

let bool =
  { encode = (fun b -> if b then "true" else "false")
  ; decode =
      (fun s ->
        match s with
        | "true" -> Ok true
        | "false" -> Ok false
        | _ -> Error ("invalid boolean " ^ String.escaped s))
  }
;;

type error =
  { code : [ `Bad_request | `Unauthorized | `Forbidden | `Not_found | `Internal ]
  ; message : string
  }

let status_of_error err =
  match err.code with
  | `Bad_request -> Ax.Status.bad_request
  | `Unauthorized -> Ax.Status.unauthorized
  | `Forbidden -> Ax.Status.forbidden
  | `Not_found -> Ax.Status.not_found
  | `Internal -> Ax.Status.internal_error
;;

type kind =
  | Query
  | Mutation

type ('req, 'res) proc =
  { name : string
  ; kind : kind
  ; (* Erased wire dispatcher: raw codec string in, raw codec string out.
     Type safety is recovered at the boundary by the per-procedure codecs. *)
    dispatch : Ax.Context.t -> string -> (string, error) result
  ; invoke : Ax.Context.t -> 'req -> ('res, error) result
  }

type entry =
  { kind : kind
  ; dispatch : Ax.Context.t -> string -> (string, error) result
  }

type router = { procs : entry StringMap.t }

let empty = { procs = StringMap.empty }

let validate_name name =
  let bad =
    String.length name = 0
    || String.exists
         (fun c ->
            c = '/' || c = '?' || c = '#' || c = ' ' || c = '\t' || c = '\r' || c = '\n')
         name
  in
  if bad then invalid_arg ("Ax_rpc: invalid procedure name " ^ String.escaped name)
;;

let make_proc name kind input output f =
  validate_name name;
  let dispatch ctx raw =
    match input.decode raw with
    | Error m -> Error { code = `Bad_request; message = m }
    | Ok req ->
      (match f ctx req with
       | Error e -> Error e
       | Ok v -> Ok (output.encode v))
  in
  { name; kind; dispatch; invoke = f }
;;

let query name ~input ~output f = make_proc name Query input output f
let mutation name ~input ~output f = make_proc name Mutation input output f
let proc_name p = p.name

let add p router =
  if StringMap.mem p.name router.procs
  then invalid_arg ("Ax_rpc.add: duplicate procedure " ^ String.escaped p.name)
  else
    { procs = StringMap.add p.name { kind = p.kind; dispatch = p.dispatch } router.procs }
;;

let proc p router = add p router

let escape_json s =
  let b = Buffer.create (String.length s + 16) in
  for i = 0 to String.length s - 1 do
    let c = s.[i] in
    match c with
    | '"' -> Buffer.add_string b "\\\""
    | '\\' -> Buffer.add_string b "\\\\"
    | '\n' -> Buffer.add_string b "\\n"
    | '\r' -> Buffer.add_string b "\\r"
    | '\t' -> Buffer.add_string b "\\t"
    | '\b' -> Buffer.add_string b "\\b"
    | '\x0C' -> Buffer.add_string b "\\f"
    | _ when Char.code c < 0x20 ->
      Buffer.add_string b (Printf.sprintf "\\u%04x" (Char.code c))
    | _ -> Buffer.add_char b c
  done;
  Buffer.contents b
;;

let code_str = function
  | `Bad_request -> "bad_request"
  | `Unauthorized -> "unauthorized"
  | `Forbidden -> "forbidden"
  | `Not_found -> "not_found"
  | `Internal -> "internal"
;;

let default_encode_error err =
  "{\"error\":{\"code\":\""
  ^ code_str err.code
  ^ "\",\"message\":\""
  ^ escape_json err.message
  ^ "\"}}"
;;

(* ["/rpc/"] -> ["/rpc"], ["rpc"] -> ["/rpc"], [""] -> [""] *)
let normalize_prefix p =
  let rec strip s =
    let n = String.length s in
    if n > 0 && s.[n - 1] = '/' then strip (String.sub s 0 (n - 1)) else s
  in
  let p = strip p in
  if String.length p > 0 && p.[0] <> '/' then "/" ^ p else p
;;

(* [Some name] when [path] is [prefix] itself or [prefix/name]; the name
   may still contain '/' which simply fails the procedure lookup. *)
let route_name prefix path =
  let plen = String.length prefix
  and hlen = String.length path in
  if plen = 0
  then if hlen > 0 && path.[0] = '/' then Some (String.sub path 1 (hlen - 1)) else None
  else if hlen >= plen && String.sub path 0 plen = prefix
  then
    if hlen = plen
    then Some ""
    else if path.[plen] = '/'
    then Some (String.sub path (plen + 1) (hlen - plen - 1))
    else None
  else None
;;

let fallback_ctx () =
  Ax.Context.create
    (Ax.Request.make
       Ax.Method.Get
       (Ax.Request.Target.make "/rpc")
       Ax.Version.Http11
       Ax.Headers.empty
       Ax.Body.empty)
    Ax.Router.Params.empty
;;

let mount
      ?(prefix = "/rpc")
      ?(max_body_bytes = 1_048_576)
      ?(content_type = "application/json; charset=utf-8")
      ?(encode_error = default_encode_error)
      router
      app
  =
  let prefix = normalize_prefix prefix in
  let json_respond version status body =
    Ax.Response.make
      ~version
      status
      (Ax.Headers.of_list_exn [ "content-type", content_type ])
      (Ax.Body.of_string body)
  in
  let err_respond version err =
    json_respond version (status_of_error err) (encode_error err)
  in
  let bad_request version msg =
    err_respond version { code = `Bad_request; message = msg }
  in
  let method_not_allowed version allow =
    Ax.Response.make
      ~version
      Ax.Status.method_not_allowed
      (Ax.Headers.of_list_exn [ "content-type", content_type; "allow", allow ])
      (Ax.Body.of_string
         (encode_error
            { code = `Bad_request; message = "method not allowed for this procedure" }))
  in
  let run_query version ctx e =
    match Ax.Extract.Query.string_opt "input" ctx with
    | Error ex ->
      bad_request version ("invalid query string: " ^ Ax.Extract.Extractor.to_string ex)
    | Ok raw ->
      let raw =
        match raw with
        | Some s -> s
        | None -> ""
      in
      (match e.dispatch ctx raw with
       | Ok out -> json_respond version Ax.Status.ok out
       | Error err -> err_respond version err)
  in
  let run_mutation version ctx e =
    match Ax.Extract.Body.raw_bounded ~max_bytes:max_body_bytes ctx with
    | Error (Ax.Extract.Extractor.Body_too_large { max_bytes = maxb; actual_bytes = act })
      ->
      json_respond
        version
        Ax.Status.payload_too_large
        (encode_error
           { code = `Bad_request
           ; message =
               Printf.sprintf
                 "request body too large: %d bytes exceeds limit of %d bytes"
                 act
                 maxb
           })
    | Error ex ->
      bad_request version ("invalid request body: " ^ Ax.Extract.Extractor.to_string ex)
    | Ok raw ->
      (match e.dispatch ctx raw with
       | Ok out -> json_respond version Ax.Status.ok out
       | Error err -> err_respond version err)
  in
  let dispatch ctx =
    let req = Ax.Context.request ctx in
    let version = Ax.Request.version req in
    let path = Ax.Request.Target.path (Ax.Request.target req) in
    match route_name prefix path with
    | None -> Ax_core.Error_handling.not_found ()
    | Some name ->
      (match StringMap.find_opt name router.procs with
       | None ->
         err_respond version { code = `Not_found; message = "unknown procedure: " ^ name }
       | Some e ->
         (match e.kind, Ax.Request.method_ req with
          | Query, Ax.Method.Get -> run_query version ctx e
          | Mutation, Ax.Method.Post -> run_mutation version ctx e
          | Query, _ -> method_not_allowed version "GET"
          | Mutation, _ -> method_not_allowed version "POST"))
  in
  (* [App.not_found] is the only mount point that sees unmatched paths:
     [App.use] middleware is baked into matched routes only, and the
     default 404 bypasses the pipeline entirely. *)
  Ax.App.not_found dispatch app
;;

let call router ?ctx proc input =
  if not (StringMap.mem proc.name router.procs)
  then invalid_arg ("Ax_rpc.call: procedure not registered: " ^ proc.name)
  else (
    let ctx =
      match ctx with
      | Some c -> c
      | None -> fallback_ctx ()
    in
    proc.invoke ctx input)
;;
