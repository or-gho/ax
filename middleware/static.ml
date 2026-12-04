type config =
  { prefix : string
  ; root : string
  ; index : string option
  ; cache_control : string option
  ; max_file_bytes : int
  }

let default_max_file_bytes = 16 * 1024 * 1024

let default_config ~prefix ~root =
  { prefix
  ; root
  ; index = Some "index.html"
  ; cache_control = Some "public, max-age=3600"
  ; max_file_bytes = default_max_file_bytes
  }
;;

let normalize_prefix p =
  assert (String.length p > 0 && p.[0] = '/');
  if String.length p > 1 && p.[String.length p - 1] = '/'
  then String.sub p 0 (String.length p - 1)
  else p
;;

(* [""] and ["/"] both mean "match every path" for [dir]. *)
let normalize_dir_prefix = function
  | "" | "/" -> "/"
  | p ->
    if String.length p > 0 && p.[0] = '/'
    then normalize_prefix p
    else invalid_arg "Static.dir: prefix must start with '/'"
;;

let rel_of_path prefix path =
  let plen = String.length prefix in
  if path = prefix
  then Some ""
  else if plen = 1 && prefix = "/" && String.length path > 1
  then Some (String.sub path 1 (String.length path - 1))
  else if String.length path >= plen + 1 && String.sub path 0 (plen + 1) = prefix ^ "/"
  then Some (String.sub path (plen + 1) (String.length path - plen - 1))
  else None
;;

let hex_val c =
  if c >= '0' && c <= '9'
  then Some (Char.code c - Char.code '0')
  else if c >= 'a' && c <= 'f'
  then Some (Char.code c - Char.code 'a' + 10)
  else if c >= 'A' && c <= 'F'
  then Some (Char.code c - Char.code 'A' + 10)
  else None
;;

(* Percent-decodes a URL path segment string. ['+'] is literal in paths.
   Returns [None] on a truncated or non-hex escape. *)
let pct_decode s =
  if not (String.contains s '%')
  then Some s
  else (
    let n = String.length s in
    let buf = Buffer.create n in
    let i = ref 0 in
    let bad = ref false in
    while !i < n && not !bad do
      if s.[!i] = '%'
      then
        if !i + 2 >= n
        then bad := true
        else (
          match hex_val s.[!i + 1], hex_val s.[!i + 2] with
          | Some hi, Some lo ->
            Buffer.add_char buf (Char.chr ((hi * 16) + lo));
            i := !i + 3
          | _ -> bad := true)
      else (
        Buffer.add_char buf s.[!i];
        incr i)
    done;
    if !bad then None else Some (Buffer.contents buf))
;;

(* Traversal airlock on the DECODED relative path: NUL, backslash, and any
   "." / ".." segment are rejected before touching the filesystem. *)
let bad_rel rel =
  String.contains rel '\x00'
  || String.contains rel '\\'
  || List.exists (fun s -> s = "." || s = "..") (String.split_on_char '/' rel)
;;

let contained canonical_root canonical_target =
  canonical_target = canonical_root
  ||
  let base = if canonical_root = "/" then "/" else canonical_root ^ Filename.dir_sep in
  String.length canonical_target > String.length base
  && String.sub canonical_target 0 (String.length base) = base
;;

let mime_of_path path =
  match String.lowercase_ascii (Filename.extension path) with
  | ".html" | ".htm" -> "text/html; charset=utf-8"
  | ".css" -> "text/css; charset=utf-8"
  | ".js" | ".mjs" -> "text/javascript; charset=utf-8"
  | ".json" -> "application/json"
  | ".svg" -> "image/svg+xml"
  | ".png" -> "image/png"
  | ".jpg" | ".jpeg" -> "image/jpeg"
  | ".gif" -> "image/gif"
  | ".webp" -> "image/webp"
  | ".ico" -> "image/x-icon"
  | ".woff2" -> "font/woff2"
  | ".woff" -> "font/woff"
  | ".txt" -> "text/plain; charset=utf-8"
  | ".xml" -> "application/xml"
  | ".pdf" -> "application/pdf"
  | ".wasm" -> "application/wasm"
  | _ -> "application/octet-stream"
;;

(* Strong entity-tag would pin clients to inode-ish metadata; a weak
   validator derived from (size, mtime) is sufficient for If-None-Match
   and keeps the tag honest about its strength. *)
let etag_of_stat (st : Unix.stats) =
  let mt = Int64.to_int (Int64.of_float (st.st_mtime *. 1e9)) in
  Printf.sprintf "W/\"%x-%x\"" st.st_size mt
;;

let tag_match etag if_none_match =
  let norm s =
    let s = String.trim s in
    if String.length s >= 2 && String.sub s 0 2 = "W/"
    then String.sub s 2 (String.length s - 2)
    else s
  in
  let ours = norm etag in
  List.exists
    (fun t ->
       let t = String.trim t in
       t = "*" || norm t = ours)
    (String.split_on_char ',' if_none_match)
;;

let status code reason =
  match Ax_types.Status.make code reason with
  | Some s -> s
  | None -> assert false
;;

let text_response version st msg =
  Ax_types.Response.make
    ~version
    st
    (Ax_types.Headers.of_list_exn [ "content-type", "text/plain" ])
    (Ax_types.Body.of_string msg)
;;

let realpath path =
  try Some (Unix.realpath path) with
  | Unix.Unix_error _ -> None
;;

let stat_or_none path =
  try Some (Unix.stat path) with
  | Unix.Unix_error _ -> None
;;

let resolve_index version canonical_root dir index =
  match index with
  | None -> Error (text_response version Ax_types.Status.not_found "404 Not Found")
  | Some idx ->
    let f = Filename.concat dir idx in
    (match realpath f with
     | None -> Error (text_response version Ax_types.Status.not_found "404 Not Found")
     | Some fc ->
       if not (contained canonical_root fc)
       then Error (text_response version Ax_types.Status.forbidden "403 Forbidden")
       else (
         match stat_or_none fc with
         | Some st when st.st_kind = Unix.S_REG -> Ok (fc, st)
         | _ -> Error (text_response version Ax_types.Status.forbidden "403 Forbidden")))
;;

(* Resolves [candidate] inside [canonical_root] to a regular file, following
   [index] for directories. Every canonicalized path is re-checked against
   [canonical_root] so symlinks cannot escape the root. *)
let resolve version canonical_root candidate index =
  match realpath candidate with
  | None -> Error (text_response version Ax_types.Status.not_found "404 Not Found")
  | Some ct ->
    if not (contained canonical_root ct)
    then Error (text_response version Ax_types.Status.forbidden "403 Forbidden")
    else (
      match stat_or_none ct with
      | None -> Error (text_response version Ax_types.Status.not_found "404 Not Found")
      | Some st ->
        (match st.st_kind with
         | Unix.S_REG -> Ok (ct, st)
         | Unix.S_DIR -> resolve_index version canonical_root ct index
         | _ -> Error (text_response version Ax_types.Status.forbidden "403 Forbidden")))
;;

(* Parses a single [Range: bytes=...] header against [size]. Returns:
   [Some (Some (start, len))] satisfiable, [Some None] unsatisfiable
   (416), [None] absent or malformed (serve the full entity). *)
let parse_range headers size =
  if size = 0
  then None
  else (
    match Ax_types.Headers.get headers "range" with
    | None -> None
    | Some v ->
      let v = String.trim v in
      let unit = "bytes=" in
      if
        String.length v <= String.length unit
        || String.sub v 0 (String.length unit) <> unit
        || String.contains v ','
      then None
      else (
        let spec =
          String.sub v (String.length unit) (String.length v - String.length unit)
        in
        let dash = String.index_opt spec '-' in
        match dash with
        | None -> None
        | Some d ->
          let a = String.sub spec 0 d in
          let b = String.sub spec (d + 1) (String.length spec - d - 1) in
          let parse s =
            let s = String.trim s in
            if
              String.length s > 0
              && String.length s <= 18
              && String.for_all (fun c -> c >= '0' && c <= '9') s
            then Some (int_of_string s)
            else None
          in
          (match parse a, parse b with
           | Some lo, Some hi when a <> "" && b <> "" ->
             if lo < 0 || hi < lo || lo >= size
             then Some None
             else (
               let en = min hi (size - 1) in
               Some (Some (lo, en - lo + 1)))
           | Some lo, None when a <> "" && b = "" ->
             if lo < 0 || lo >= size then Some None else Some (Some (lo, size - lo))
           | None, Some hi when a = "" && b <> "" && hi > 0 ->
             let len = min hi size in
             Some (Some (size - len, len))
           | _ -> None)))
;;

let with_cache_control cache_control h =
  match cache_control with
  | Some cc ->
    (match Ax_types.Headers.add "cache-control" cc h with
     | Ok h -> h
     | Error _ -> h)
  | None -> h
;;

let headers_of fields cache_control =
  with_cache_control cache_control (Ax_types.Headers.of_list_exn fields)
;;

let base_headers path (st : Unix.stats) etag cache_control =
  headers_of
    [ "content-type", mime_of_path path
    ; "content-length", string_of_int st.st_size
    ; "etag", etag
    ; "accept-ranges", "bytes"
    ]
    cache_control
;;

(* Reads [len] bytes at [off]; [Error ()] when the file vanished, became
   unreadable, or shrank between [stat] and read — callers must not emit
   entity headers for a body that cannot be produced. *)
let read_slice path off len =
  try
    Ok
      (In_channel.with_open_bin path (fun ic ->
         In_channel.seek ic (Int64.of_int off);
         really_input_string ic len))
  with
  | Unix.Unix_error _ | Sys_error _ | End_of_file -> Error ()
;;

let read_file path (st : Unix.stats) = read_slice path 0 st.st_size

(* Emits the entity response: 304 on [If-None-Match], 206 on a satisfiable
   single range, 416 on an unsatisfiable one, else 200 (or a headers-only
   200 for HEAD). *)
let not_modified_response version etag cache_control =
  Ax_types.Response.make
    ~version
    (status 304 "Not Modified")
    (headers_of [ "etag", etag; "accept-ranges", "bytes" ] cache_control)
    Ax_types.Body.empty
;;

let unsatisfiable_response version (st : Unix.stats) =
  Ax_types.Response.make
    ~version
    (status 416 "Range Not Satisfiable")
    (Ax_types.Headers.of_list_exn
       [ "content-range", Printf.sprintf "bytes */%d" st.st_size ])
    Ax_types.Body.empty
;;

let partial_response
      version
      http_method
      path
      (st : Unix.stats)
      etag
      cache_control
      (start, len)
  =
  let h =
    headers_of
      [ "content-type", mime_of_path path
      ; "content-length", string_of_int len
      ; "etag", etag
      ; "accept-ranges", "bytes"
      ; ( "content-range"
        , Printf.sprintf "bytes %d-%d/%d" start (start + len - 1) st.st_size )
      ]
      cache_control
  in
  let body =
    if http_method = Ax_types.Method.Head
    then Ok Ax_types.Body.empty
    else (
      match read_slice path start len with
      | Ok s -> Ok (Ax_types.Body.of_string s)
      | Error () -> Error ())
  in
  match body with
  | Error () -> text_response version Ax_types.Status.not_found "404 Not Found"
  | Ok b -> Ax_types.Response.make ~version (status 206 "Partial Content") h b
;;

let full_response version http_method path (st : Unix.stats) etag cache_control =
  let h = base_headers path st etag cache_control in
  if http_method = Ax_types.Method.Head
  then Ax_types.Response.make ~version Ax_types.Status.ok h Ax_types.Body.empty
  else (
    match read_file path st with
    | Error () -> text_response version Ax_types.Status.not_found "404 Not Found"
    | Ok contents ->
      Ax_types.Response.make
        ~version
        Ax_types.Status.ok
        h
        (Ax_types.Body.of_string contents))
;;

(* RFC 9110 §13.1.5: [If-Range] uses strong comparison — a weak validator
   ([W/"..."]) on either side can never match, so Range processing is
   skipped and the full representation is served. *)
let if_range_matches if_range etag =
  let weak s =
    let s = String.trim s in
    String.length s >= 2 && String.sub s 0 2 = "W/"
  in
  (not (weak if_range)) && (not (weak etag)) && String.trim if_range = etag
;;

let entity_response
      version
      http_method
      req_headers
      path
      (st : Unix.stats)
      cache_control
      max_file_bytes
  =
  if st.st_size > max_file_bytes
  then text_response version Ax_types.Status.payload_too_large "413 Payload Too Large"
  else (
    let etag = etag_of_stat st in
    let not_modified =
      match Ax_types.Headers.get req_headers "if-none-match" with
      | Some v -> tag_match etag v
      | None -> false
    in
    if not_modified
    then not_modified_response version etag cache_control
    else if http_method = Ax_types.Method.Head
    then full_response version http_method path st etag cache_control
    else (
      (* [If-Range]: a present validator that does not strongly match the
         current entity disables Range processing (RFC 9110 §13.1.5). *)
      let range_allowed =
        match Ax_types.Headers.get req_headers "if-range" with
        | Some v -> if_range_matches v etag
        | None -> true
      in
      if not range_allowed
      then full_response version http_method path st etag cache_control
      else (
        match parse_range req_headers st.st_size with
        | Some None -> unsatisfiable_response version st
        | Some (Some range) ->
          partial_response version http_method path st etag cache_control range
        | None -> full_response version http_method path st etag cache_control)))
;;

let method_not_allowed version =
  Ax_types.Response.make
    ~version
    Ax_types.Status.method_not_allowed
    (Ax_types.Headers.of_list_exn [ "content-type", "text/plain"; "allow", "GET, HEAD" ])
    (Ax_types.Body.of_string "405 Method Not Allowed")
;;

type outcome =
  | NoMatch
  | Respond of Ax_types.Response.t

(* Shared request pipeline: prefix match, method gate, percent-decode,
   traversal airlock, filesystem resolution, entity response. *)
let respond config version http_method req_headers raw_path =
  (* Defensive: [Target.path] carries no query, but strip one anyway. *)
  let path =
    match String.index_opt raw_path '?' with
    | Some i -> String.sub raw_path 0 i
    | None -> raw_path
  in
  match rel_of_path config.prefix path with
  | None -> NoMatch
  | Some rel ->
    if http_method <> Ax_types.Method.Get && http_method <> Ax_types.Method.Head
    then Respond (method_not_allowed version)
    else (
      match pct_decode rel with
      | None ->
        Respond (text_response version Ax_types.Status.bad_request "400 Bad Request")
      | Some dec ->
        if bad_rel dec
        then Respond (text_response version Ax_types.Status.forbidden "403 Forbidden")
        else (
          let candidate =
            if dec = "" then config.root else Filename.concat config.root dec
          in
          match realpath config.root with
          | None ->
            Respond (text_response version Ax_types.Status.not_found "404 Not Found")
          | Some canonical_root ->
            (match resolve version canonical_root candidate config.index with
             | Error resp -> Respond resp
             | Ok (f, st) ->
               Respond
                 (entity_response
                    version
                    http_method
                    req_headers
                    f
                    st
                    config.cache_control
                    config.max_file_bytes))))
;;

let layer config =
  let cfg = { config with prefix = normalize_prefix config.prefix } in
  fun inner ctx ->
    let req = Ax_core.Context.request ctx in
    let path = Ax_types.Request.Target.path (Ax_types.Request.target req) in
    match
      respond
        cfg
        (Ax_types.Request.version req)
        (Ax_types.Request.method_ req)
        (Ax_types.Request.headers req)
        path
    with
    | NoMatch -> inner ctx
    | Respond resp -> resp
;;

let serve ~prefix ~root = layer (default_config ~prefix ~root)

(* Terminal handler variant of [serve]: non-matching paths get [404]
   instead of passing through, so it can be mounted directly on a route. *)
let handler_of_config config inner_fallback =
  fun ctx ->
  let req = Ax_core.Context.request ctx in
  let path = Ax_types.Request.Target.path (Ax_types.Request.target req) in
  match
    respond
      config
      (Ax_types.Request.version req)
      (Ax_types.Request.method_ req)
      (Ax_types.Request.headers req)
      path
  with
  | NoMatch -> inner_fallback ctx
  | Respond resp -> resp
;;

let dir
      ?(prefix = "")
      ?(index = Some "index.html")
      ?(cache_control = "public, max-age=3600")
      ?(max_file_bytes = default_max_file_bytes)
      root
  =
  if max_file_bytes < 0 then invalid_arg "Static.dir: max_file_bytes must be >= 0";
  (match realpath root with
   | None -> invalid_arg "Static.dir: root does not exist"
   | Some rr ->
     (match stat_or_none rr with
      | Some st when st.st_kind = Unix.S_DIR -> ()
      | _ -> invalid_arg "Static.dir: root is not a directory"));
  let config =
    { prefix = normalize_dir_prefix prefix
    ; root
    ; index
    ; cache_control = Some cache_control
    ; max_file_bytes
    }
  in
  handler_of_config config (fun ctx ->
    let req = Ax_core.Context.request ctx in
    text_response (Ax_types.Request.version req) Ax_types.Status.not_found "404 Not Found")
;;
