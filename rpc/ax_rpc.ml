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
  | `Bad_request -> Ax_types.Status.bad_request
  | `Unauthorized -> Ax_types.Status.unauthorized
  | `Forbidden -> Ax_types.Status.forbidden
  | `Not_found -> Ax_types.Status.not_found
  | `Internal -> Ax_types.Status.internal_error
;;

type kind =
  [ `Query
  | `Mutation
  ]

type ('req, 'res) proc =
  { name : string
  ; kind : kind
  ; in_codec : 'req codec
  ; out_codec : 'res codec
  ; (* Erased wire dispatcher: raw codec string in, raw codec string out.
     Type safety is recovered at the boundary by the per-procedure codecs. *)
    dispatch : Ax_core.Context.t -> string -> (string, error) result
  ; invoke : Ax_core.Context.t -> 'req -> ('res, error) result
  }

type entry =
  { kind : kind
  ; dispatch : Ax_core.Context.t -> string -> (string, error) result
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
  { name; kind; in_codec = input; out_codec = output; dispatch; invoke = f }
;;

let query name ~input ~output f = make_proc name `Query input output f
let mutation name ~input ~output f = make_proc name `Mutation input output f
let proc_name p = p.name
let proc_kind (p : ('req, 'res) proc) = p.kind
let input_codec (p : ('req, 'res) proc) = p.in_codec
let output_codec (p : ('req, 'res) proc) = p.out_codec
let make_codec ~encode ~decode = { encode; decode }

let add p router =
  if StringMap.mem p.name router.procs
  then invalid_arg ("Ax_rpc.add: duplicate procedure " ^ String.escaped p.name)
  else
    { procs = StringMap.add p.name { kind = p.kind; dispatch = p.dispatch } router.procs }
;;

let proc p router = add p router

let[@inline] [@zero_alloc] needs_json_escape c =
  c = '"' || c = '\\' || Char.code c < 0x20
;;

let escape_json s =
  let n = String.length s in
  (* Fast path: a string with no escapes needed is returned as-is —
     zero allocation for the common case. *)
  let rec dirty i = i < n && (needs_json_escape s.[i] || dirty (i + 1)) in
  if not (dirty 0)
  then s
  else
    let b = Buffer.create (n + 16) in
    for i = 0 to n - 1 do
      let c = s.[i] in
      if needs_json_escape c
      then
        match c with
        | '"' -> Buffer.add_string b "\\\""
        | '\\' -> Buffer.add_string b "\\\\"
        | '\n' -> Buffer.add_string b "\\n"
        | '\r' -> Buffer.add_string b "\\r"
        | '\t' -> Buffer.add_string b "\\t"
        | '\b' -> Buffer.add_string b "\\b"
        | '\x0C' -> Buffer.add_string b "\\f"
        | _ -> Buffer.add_string b (Printf.sprintf "\\u%04x" (Char.code c))
      else Buffer.add_char b c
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

(* Zero-allocation prefix check: [String.sub path 0 plen = prefix] used
   to allocate a substring on every mounted request. *)
let[@inline] str_starts_with s p =
  let n = String.length p in
  String.length s >= n
  &&
  let rec go i = i >= n || (s.[i] = p.[i] && go (i + 1)) in
  go 0
;;

(* [Some name] when [path] is [prefix] itself or [prefix/name]; the name
   may still contain '/' which simply fails the procedure lookup. *)
let route_name prefix path =
  let plen = String.length prefix
  and hlen = String.length path in
  if plen = 0
  then if hlen > 0 && path.[0] = '/' then Some (String.sub path 1 (hlen - 1)) else None
  else if hlen >= plen && str_starts_with path prefix
  then
    if hlen = plen
    then Some ""
    else if path.[plen] = '/'
    then Some (String.sub path (plen + 1) (hlen - plen - 1))
    else None
  else None
;;

let fallback_ctx () =
  Ax_core.Context.create
    (Ax_types.Request.make
       Ax_types.Method.Get
       (Ax_types.Request.Target.make "/rpc")
       Ax_types.Version.Http11
       Ax_types.Headers.empty
       Ax_types.Body.empty)
    Ax_router.Params.empty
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
    Ax_types.Response.make
      ~version
      status
      (Ax_types.Headers.of_list_exn [ "content-type", content_type ])
      (Ax_types.Body.of_string body)
  in
  let err_respond version err =
    json_respond version (status_of_error err) (encode_error err)
  in
  let bad_request version msg =
    err_respond version { code = `Bad_request; message = msg }
  in
  let method_not_allowed version allow =
    Ax_types.Response.make
      ~version
      Ax_types.Status.method_not_allowed
      (Ax_types.Headers.of_list_exn [ "content-type", content_type; "allow", allow ])
      (Ax_types.Body.of_string
         (encode_error
            { code = `Bad_request; message = "method not allowed for this procedure" }))
  in
  let run_query version ctx e =
    match Ax_extract.Query.string_opt "input" ctx with
    | Error ex ->
      bad_request version ("invalid query string: " ^ Ax_extract.Extractor.to_string ex)
    | Ok raw ->
      let raw =
        match raw with
        | Some s -> s
        | None -> ""
      in
      (match e.dispatch ctx raw with
       | Ok out -> json_respond version Ax_types.Status.ok out
       | Error err -> err_respond version err)
  in
  let run_mutation version ctx e =
    match Ax_extract.Body.raw_bounded ~max_bytes:max_body_bytes ctx with
    | Error (Ax_extract.Extractor.Body_too_large { max_bytes = maxb; actual_bytes = act })
      ->
      json_respond
        version
        Ax_types.Status.payload_too_large
        (encode_error
           { code = `Bad_request
           ; message =
               Printf.sprintf
                 "request body too large: %d bytes exceeds limit of %d bytes"
                 act
                 maxb
           })
    | Error ex ->
      bad_request version ("invalid request body: " ^ Ax_extract.Extractor.to_string ex)
    | Ok raw ->
      (match e.dispatch ctx raw with
       | Ok out -> json_respond version Ax_types.Status.ok out
       | Error err -> err_respond version err)
  in
  let dispatch ctx =
    let req = Ax_core.Context.request ctx in
    let version = Ax_types.Request.version req in
    let path = Ax_types.Request.Target.path (Ax_types.Request.target req) in
    match route_name prefix path with
    | None -> Ax_core.Error_handling.not_found ()
    | Some name ->
      (match StringMap.find_opt name router.procs with
       | None ->
         err_respond version { code = `Not_found; message = "unknown procedure: " ^ name }
       | Some e ->
         (match e.kind, Ax_types.Request.method_ req with
          | `Query, Ax_types.Method.Get -> run_query version ctx e
          | `Mutation, Ax_types.Method.Post -> run_mutation version ctx e
          | `Query, _ -> method_not_allowed version "GET"
          | `Mutation, _ -> method_not_allowed version "POST"))
  in
  (* Register [dispatch] as real wildcard routes (one per concrete method)
     instead of [App.not_found]: matched routes are wrapped by [App.use]
     middleware and survive [App.merge]/[App.scope], whereas [not_found]
     handlers bypass route middleware composition and are dropped when
     sub-apps merge. [prefix ^ "/*"] also covers [prefix] itself, so
     prefix-root and nested unknown paths keep their JSON 404s. *)
  let methods =
    [ Ax_types.Method.Get
    ; Ax_types.Method.Post
    ; Ax_types.Method.Put
    ; Ax_types.Method.Delete
    ; Ax_types.Method.Patch
    ; Ax_types.Method.Head
    ; Ax_types.Method.Options
    ; Ax_types.Method.Connect
    ; Ax_types.Method.Trace
    ]
  in
  List.fold_left
    (fun app m -> Ax_core.App.route m (prefix ^ "/*") dispatch app)
    app
    methods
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

module Client = struct
  type wire_request =
    { meth : [ `GET | `POST ]
    ; path : string
    ; query : (string * string) list
    ; headers : (string * string) list
    ; body : string
    }

  let is_unreserved c =
    (c >= 'A' && c <= 'Z')
    || (c >= 'a' && c <= 'z')
    || (c >= '0' && c <= '9')
    || c = '-'
    || c = '_'
    || c = '.'
    || c = '~'
  ;;

  let hex_digits = "0123456789ABCDEF"

  let pct_encode s =
    let n = String.length s in
    (* Fast path: a fully-unreserved string needs no Buffer at all. *)
    let rec clean i = i >= n || (is_unreserved s.[i] && clean (i + 1)) in
    if clean 0
    then s
    else
      let b = Buffer.create n in
      String.iter
        (fun c ->
           if is_unreserved c
           then Buffer.add_char b c
           else (
             let v = Char.code c in
             Buffer.add_char b '%';
             Buffer.add_char b hex_digits.[v lsr 4];
             Buffer.add_char b hex_digits.[v land 0xF]))
        s;
      Buffer.contents b
  ;;

  let request_uri req =
    match req.query with
    | [] -> req.path
    | qs ->
      req.path
      ^ "?"
      ^ String.concat "&" (List.map (fun (k, v) -> pct_encode k ^ "=" ^ pct_encode v) qs)
  ;;

  let encode_request
        ?(prefix = "/rpc")
        ?(content_type = "application/json; charset=utf-8")
        (proc : ('req, 'res) proc)
        req
    =
    let prefix = normalize_prefix prefix in
    let encoded = proc.in_codec.encode req in
    let path = prefix ^ "/" ^ proc.name in
    match proc.kind with
    | `Query ->
      { meth = `GET
      ; path
      ; query = (if encoded = "" then [] else [ "input", encoded ])
      ; headers = []
      ; body = ""
      }
    | `Mutation ->
      { meth = `POST
      ; path
      ; query = []
      ; headers = [ "content-type", content_type ]
      ; body = encoded
      }
  ;;

  let hex_val c =
    match c with
    | '0' .. '9' -> Char.code c - Char.code '0'
    | 'a' .. 'f' -> Char.code c - Char.code 'a' + 10
    | 'A' .. 'F' -> Char.code c - Char.code 'A' + 10
    | _ -> -1
  ;;

  let add_utf8 b cp =
    if cp < 0x80
    then Buffer.add_char b (Char.chr cp)
    else if cp < 0x800
    then (
      Buffer.add_char b (Char.chr (0xC0 lor (cp lsr 6)));
      Buffer.add_char b (Char.chr (0x80 lor (cp land 0x3F))))
    else (
      Buffer.add_char b (Char.chr (0xE0 lor (cp lsr 12)));
      Buffer.add_char b (Char.chr (0x80 lor ((cp lsr 6) land 0x3F)));
      Buffer.add_char b (Char.chr (0x80 lor (cp land 0x3F))))
  ;;

  (* Decode a JSON string starting at [i] (s.[i] = '"'); returns
     [(decoded, next_pos)] or [None] on malformed input. *)
  let rec parse_json_string s i =
    let n = String.length s in
    if i >= n || s.[i] <> '"'
    then None
    else (
      (* Fast path: no backslash before the closing quote means the
         decoded string is a plain slice — one [String.sub] instead of a
         [Buffer.t] plus its growth copies. Returns the quote index, or
         [-1] on unterminated input / [-2] when an escape is present. *)
      let rec scan j =
        if j >= n
        then -1
        else
          let c = s.[j] in
          if c = '"'
          then j
          else if c = '\\'
          then -2
          else scan (j + 1)
      in
      match scan (i + 1) with
      | j when j >= 0 -> Some (String.sub s (i + 1) (j - i - 1), j + 1)
      | -2 -> parse_json_string_escaped s i n
      | _ -> None)
  and parse_json_string_escaped s i n =
      let b = Buffer.create 16 in
      let rec loop j =
        if j >= n
        then None
        else (
          match s.[j] with
          | '"' -> Some (Buffer.contents b, j + 1)
          | '\\' ->
            if j + 1 >= n
            then None
            else (
              match s.[j + 1] with
              | '"' ->
                Buffer.add_char b '"';
                loop (j + 2)
              | '\\' ->
                Buffer.add_char b '\\';
                loop (j + 2)
              | '/' ->
                Buffer.add_char b '/';
                loop (j + 2)
              | 'b' ->
                Buffer.add_char b '\b';
                loop (j + 2)
              | 'f' ->
                Buffer.add_char b '\x0C';
                loop (j + 2)
              | 'n' ->
                Buffer.add_char b '\n';
                loop (j + 2)
              | 'r' ->
                Buffer.add_char b '\r';
                loop (j + 2)
              | 't' ->
                Buffer.add_char b '\t';
                loop (j + 2)
              | 'u' ->
                if j + 5 < n
                then (
                  let h = ref 0
                  and ok = ref true in
                  for k = j + 2 to j + 5 do
                    let v = hex_val s.[k] in
                    if v < 0 then ok := false else h := (!h lsl 4) lor v
                  done;
                  if not !ok
                  then None
                  else (
                    let cp = !h in
                    if cp >= 0xD800 && cp <= 0xDBFF && j + 11 < n
                    then
                      if
                        (* high surrogate: expect a \uDC00-\uDFFF low *)
                        s.[j + 6] = '\\' && s.[j + 7] = 'u'
                      then (
                        let h2 = ref 0
                        and ok2 = ref true in
                        for k = j + 8 to j + 11 do
                          let v = hex_val s.[k] in
                          if v < 0 then ok2 := false else h2 := (!h2 lsl 4) lor v
                        done;
                        if (not !ok2) || !h2 < 0xDC00 || !h2 > 0xDFFF
                        then (
                          add_utf8 b 0xFFFD;
                          loop (j + 6))
                        else (
                          let cp2 = 0x10000 + ((cp - 0xD800) lsl 10) + (!h2 - 0xDC00) in
                          add_utf8 b cp2;
                          loop (j + 12)))
                      else (
                        add_utf8 b 0xFFFD;
                        loop (j + 6))
                    else if cp >= 0xDC00 && cp <= 0xDFFF
                    then (
                      add_utf8 b 0xFFFD;
                      loop (j + 6))
                    else (
                      add_utf8 b cp;
                      loop (j + 6))))
                else None
              | _ -> None)
          | c ->
            Buffer.add_char b c;
            loop (j + 1))
      in
      loop (i + 1)
  ;;

  (* Zero-allocation literal match: [String.sub s i l = lit] used to
     allocate a fresh substring on every envelope probe. *)
  let region_eq s i lit =
    let l = String.length lit in
    let n = String.length s in
    i + l <= n
    &&
    let rec go k = k >= l || (s.[i + k] = lit.[k] && go (k + 1)) in
    go 0
  ;;

  let expect_lit s i lit =
    if region_eq s i lit then Some (i + String.length lit) else None
  ;;

  let only_ws s i =
    let rec go j =
      j >= String.length s
      || ((let c = s.[j] in
           c = ' ' || c = '\t' || c = '\n' || c = '\r')
          && go (j + 1))
    in
    go i
  ;;

  let code_of_str = function
    | "bad_request" -> Some `Bad_request
    | "unauthorized" -> Some `Unauthorized
    | "forbidden" -> Some `Forbidden
    | "not_found" -> Some `Not_found
    | "internal" -> Some `Internal
    | _ -> None
  ;;

  (* Parse the [{"error":{"code":"...","message":"..."}}] body emitted by
     [default_encode_error]; [None] for any other shape. *)
  let parse_error_body body =
    match expect_lit body 0 "{\"error\":{\"code\":" with
    | None -> None
    | Some i ->
      (match parse_json_string body i with
       | None -> None
       | Some (cs, j) ->
         (match expect_lit body j ",\"message\":" with
          | None -> None
          | Some k ->
            (match parse_json_string body k with
             | None -> None
             | Some (msg, m) ->
               (match expect_lit body m "}}" with
                | None -> None
                | Some e ->
                  if only_ws body e
                  then (
                    match code_of_str cs with
                    | Some code -> Some { code; message = msg }
                    | None -> None)
                  else None))))
  ;;

  let status_fallback = function
    | 400 -> `Bad_request
    | 401 -> `Unauthorized
    | 403 -> `Forbidden
    | 404 -> `Not_found
    | _ -> `Internal
  ;;

  let decode_response proc ~status ~body =
    if status = 200
    then (
      match proc.out_codec.decode body with
      | Ok v -> Ok v
      | Error m -> Error { code = `Internal; message = "RPC output decode failed: " ^ m })
    else (
      match parse_error_body body with
      | Some e -> Error e
      | None -> Error { code = status_fallback status; message = body })
  ;;
end
