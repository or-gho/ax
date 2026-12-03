type config =
  { prefix : string
  ; root : string
  ; index : string option
  ; cache_control : string option
  }

let default_config ~prefix ~root =
  { prefix; root; index = Some "index.html"; cache_control = Some "public, max-age=3600" }
;;

let normalize_prefix p =
  assert (String.length p > 0 && p.[0] = '/');
  if String.length p > 1 && p.[String.length p - 1] = '/'
  then String.sub p 0 (String.length p - 1)
  else p
;;

let rel_of_path prefix path =
  let plen = String.length prefix in
  if path = prefix
  then Some ""
  else if plen = 1 && prefix = "/" && String.length path > 1
  then Some (String.sub path 1 (String.length path - 1))
  else if String.length path > plen + 1 && String.sub path 0 (plen + 1) = prefix ^ "/"
  then Some (String.sub path (plen + 1) (String.length path - plen - 1))
  else None
;;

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
  | ".woff2" | ".woff" -> "font/woff2"
  | ".xml" -> "application/xml"
  | ".pdf" -> "application/pdf"
  | ".txt" -> "text/plain; charset=utf-8"
  | ".wasm" -> "application/wasm"
  | _ -> "application/octet-stream"
;;

let etag_of_stat (st : Unix.stats) =
  let mt = Int64.to_int (Int64.of_float (st.st_mtime *. 1e9)) in
  Printf.sprintf "W/\"%x-%x\"" st.st_size mt
;;

let weak_match etag if_none_match =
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

let text_response version status msg =
  Ax_types.Response.make
    ~version
    status
    (Ax_types.Headers.of_list_exn [ "content-type", "text/plain" ])
    (Ax_types.Body.of_string msg)
;;

let not_modified_status =
  match Ax_types.Status.of_int 304 with
  | Some s -> s
  | None -> assert false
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

let read_file path st =
  try
    Some
      (In_channel.with_open_bin path (fun ic ->
         really_input_string ic (in_channel_length ic)))
  with
  | _ -> None
;;

let file_response version http_method req_headers path st cache_control =
  let etag = etag_of_stat st in
  let h0 =
    Ax_types.Headers.of_list_exn
      [ "content-type", mime_of_path path
      ; "content-length", string_of_int st.st_size
      ; "etag", etag
      ]
  in
  let h =
    match cache_control with
    | Some cc ->
      (match Ax_types.Headers.add "cache-control" cc h0 with
       | Ok h -> h
       | Error _ -> h0)
    | None -> h0
  in
  let not_modified =
    match Ax_types.Headers.get req_headers "if-none-match" with
    | Some v -> weak_match etag v
    | None -> false
  in
  if not_modified
  then Ax_types.Response.make ~version not_modified_status h Ax_types.Body.empty
  else if http_method = Ax_types.Method.Head
  then Ax_types.Response.make ~version Ax_types.Status.ok h Ax_types.Body.empty
  else (
    match read_file path st with
    | None -> text_response version Ax_types.Status.not_found "404 Not Found"
    | Some contents ->
      Ax_types.Response.make
        ~version
        Ax_types.Status.ok
        h
        (Ax_types.Body.of_string contents))
;;

let method_not_allowed version =
  Ax_types.Response.make
    ~version
    Ax_types.Status.method_not_allowed
    (Ax_types.Headers.of_list_exn [ "content-type", "text/plain"; "allow", "GET, HEAD" ])
    (Ax_types.Body.of_string "405 Method Not Allowed")
;;

let layer config =
  let prefix = normalize_prefix config.prefix in
  fun inner ctx ->
    let req = Ax_core.Context.request ctx in
    let version = Ax_types.Request.version req in
    let path = Ax_types.Request.Target.path (Ax_types.Request.target req) in
    match rel_of_path prefix path with
    | None -> inner ctx
    | Some rel ->
      let http_method = Ax_types.Request.method_ req in
      if http_method <> Ax_types.Method.Get && http_method <> Ax_types.Method.Head
      then method_not_allowed version
      else if bad_rel rel
      then text_response version Ax_types.Status.bad_request "400 Bad Request"
      else (
        let candidate =
          if rel = "" then config.root else Filename.concat config.root rel
        in
        match realpath config.root with
        | None -> text_response version Ax_types.Status.not_found "404 Not Found"
        | Some canonical_root ->
          (match resolve version canonical_root candidate config.index with
           | Error resp -> resp
           | Ok (f, st) ->
             file_response
               version
               http_method
               (Ax_types.Request.headers req)
               f
               st
               config.cache_control))
;;

let serve ~prefix ~root = layer (default_config ~prefix ~root)

(* ================= dir: standalone safe static-file handler ================= *)

let hex_val c =
  if c >= '0' && c <= '9'
  then Some (Char.code c - Char.code '0')
  else if c >= 'a' && c <= 'f'
  then Some (Char.code c - Char.code 'a' + 10)
  else if c >= 'A' && c <= 'F'
  then Some (Char.code c - Char.code 'A' + 10)
  else None

(* Percent-decodes [%XX] escapes; [None] on truncated or non-hex input. *)
let percent_decode s =
  let n = String.length s in
  let buf = Buffer.create n in
  let rec go i =
    if i >= n
    then Some (Buffer.contents buf)
    else if s.[i] = '%'
    then
      if i + 2 < n
      then (
        match hex_val s.[i + 1], hex_val s.[i + 2] with
        | Some a, Some b ->
          Buffer.add_char buf (Char.unsafe_chr (a * 16 + b));
          go (i + 3)
        | _ -> None)
      else None
    else (
      Buffer.add_char buf s.[i];
      go (i + 1))
  in
  go 0
;;

(* [403] airlock: decoded path must not contain NUL, backslash, or any
   [".."] segment. Checked before any filesystem access. *)
let traversal_bad rel =
  String.contains rel '\x00'
  || String.contains rel '\\'
  || List.exists (fun s -> s = "..") (String.split_on_char '/' rel)
;;

(* Relative path inside [prefix]; [None] when the request path is outside
   the mount point (caller answers 404). *)
let dir_rel prefix path =
  if prefix = "" || prefix = "/"
  then
    if String.length path > 1
    then Some (String.sub path 1 (String.length path - 1))
    else Some ""
  else rel_of_path (normalize_prefix prefix) path
;;

let status_partial =
  match Ax_types.Status.of_int 206 with
  | Some s -> s
  | None -> assert false

let status_range_not_satisfiable =
  match Ax_types.Status.of_int 416 with
  | Some s -> s
  | None -> assert false

(* Strong entity-tag derived from (mtime, size). *)
let strong_etag (st : Unix.stats) =
  let mt = Int64.to_int (Int64.of_float (st.st_mtime *. 1e9)) in
  Printf.sprintf "\"%x-%x\"" st.st_size mt
;;

(* [If-None-Match] per RFC 9110 §13.1.2 weak comparison: [*], single tags,
   and comma-separated lists with optional [W/] prefixes. *)
let etag_matches etag if_none_match =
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

(* Parses a single [Range: bytes=...] unit. Returns:
   - [Some (start, len)]: satisfiable byte range
   - [None]: header absent/malformed/ignored — serve the full body
   - [Some (-1, total)]: unsatisfiable — caller answers 416 *)
let parse_range value total =
  let v = String.trim value in
  if String.length v < 6 || String.sub v 0 6 <> "bytes="
  then None
  else (
    let spec = String.trim (String.sub v 6 (String.length v - 6)) in
    if String.contains spec ','
    then None
    else (
      match String.index_opt spec '-' with
      | None -> None
      | Some dash ->
        let a = String.trim (String.sub spec 0 dash) in
        let b =
          String.trim (String.sub spec (dash + 1) (String.length spec - dash - 1))
        in
        let num s =
          if s = ""
          then None
          else
            try Some (int_of_string s) with
            | _ -> None
        in
        match num a, num b with
        | None, None -> None
        | Some s, None ->
          if s < 0 || s >= total || total <= 0
          then Some (-1, total)
          else Some (s, total - s)
        | None, Some n ->
          if n <= 0 || total <= 0
          then Some (-1, total)
          else
            let len = min n total in
            Some (total - len, len)
        | Some s, Some e ->
          if s < 0 || e < s || s >= total || total <= 0
          then Some (-1, total)
          else Some (s, min (e - s + 1) (total - s))))
;;

let headers_of_list fields =
  match Ax_types.Headers.of_list fields with
  | Ok h -> h
  | Error _ -> Ax_types.Headers.empty

let dir_error version status msg =
  Ax_types.Response.make
    ~version
    status
    (headers_of_list [ "content-type", "text/plain" ])
    (Ax_types.Body.of_string msg)
;;

let dir_method_not_allowed version =
  Ax_types.Response.make
    ~version
    Ax_types.Status.method_not_allowed
    (headers_of_list [ "content-type", "text/plain"; "allow", "GET, HEAD" ])
    (Ax_types.Body.of_string "405 Method Not Allowed")
;;

(* Reads [len] bytes of [path] starting at [start]; [None] on I/O failure. *)
let read_range path start len =
  try
    let ic = open_in_bin path in
    let r =
      try
        seek_in ic start;
        Some (really_input_string ic len)
      with
      | _ -> None
    in
    close_in ic;
    r
  with
  | _ -> None
;;

let dir_file_response version http_method req_headers path (st : Unix.stats) cache_control range =
  let total = st.st_size in
  let etag = strong_etag st in
  let base_fields =
    [ "content-type", mime_of_path path
    ; "etag", etag
    ; "accept-ranges", "bytes"
    ]
    @ (match cache_control with
       | Some cc -> [ "cache-control", cc ]
       | None -> [])
  in
  let not_modified =
    match Ax_types.Headers.get req_headers "if-none-match" with
    | Some v -> etag_matches etag v
    | None -> false
  in
  if not_modified
  then
    Ax_types.Response.make
      ~version
      not_modified_status
      (headers_of_list base_fields)
      Ax_types.Body.empty
  else (
    match range with
    | Some (-1, _) ->
      Ax_types.Response.make
        ~version
        status_range_not_satisfiable
        (headers_of_list
           (base_fields @ [ "content-range", Printf.sprintf "bytes */%d" total ]))
        Ax_types.Body.empty
    | Some (start, len) ->
      let fields =
        base_fields
        @ [ "content-length", string_of_int len
          ; "content-range",
            Printf.sprintf "bytes %d-%d/%d" start (start + len - 1) total
          ]
      in
      let h = headers_of_list fields in
      if http_method = Ax_types.Method.Head
      then Ax_types.Response.make ~version status_partial h Ax_types.Body.empty
      else (
        match read_range path start len with
        | None -> dir_error version Ax_types.Status.not_found "404 Not Found"
        | Some chunk ->
          Ax_types.Response.make ~version status_partial h (Ax_types.Body.of_string chunk))
    | None ->
      let fields = base_fields @ [ "content-length", string_of_int total ] in
      let h = headers_of_list fields in
      if http_method = Ax_types.Method.Head
      then Ax_types.Response.make ~version Ax_types.Status.ok h Ax_types.Body.empty
      else (
        match read_range path 0 total with
        | None -> dir_error version Ax_types.Status.not_found "404 Not Found"
        | Some contents ->
          Ax_types.Response.make ~version Ax_types.Status.ok h (Ax_types.Body.of_string contents)))
;;

let dir_serve_file max_file_bytes version method_ req_headers path (st : Unix.stats) cache_control =
  if st.st_size > max_file_bytes
  then dir_error version Ax_types.Status.payload_too_large "413 Payload Too Large"
  else
    let range =
      match Ax_types.Headers.get req_headers "range" with
      | Some v -> parse_range v st.st_size
      | None -> None
    in
    dir_file_response version method_ req_headers path st cache_control range
;;

let dir_serve_index real_root max_file_bytes index version method_ req_headers (ct : string)
    cache_control =
  match index with
  | None -> dir_error version Ax_types.Status.not_found "404 Not Found"
  | Some idx ->
    let f = Filename.concat ct idx in
    (match realpath f with
     | None -> dir_error version Ax_types.Status.not_found "404 Not Found"
     | Some fc ->
       if not (contained real_root fc)
       then dir_error version Ax_types.Status.forbidden "403 Forbidden"
       else (
         match stat_or_none fc with
         | Some st when st.st_kind = Unix.S_REG ->
           dir_serve_file max_file_bytes version method_ req_headers fc st
             cache_control
         | _ -> dir_error version Ax_types.Status.not_found "404 Not Found"))
;;

let dir ?(prefix = "") ?(index = Some "index.html") ?cache_control
    ?(max_file_bytes = 16 * 1024 * 1024) root =
  let real_root =
    try Unix.realpath root
    with
    | Unix.Unix_error _ -> invalid_arg "Static.dir: root does not exist"
  in
  (match stat_or_none real_root with
   | Some st when st.st_kind = Unix.S_DIR -> ()
   | _ -> invalid_arg "Static.dir: root is not a directory");
  if max_file_bytes < 0 then invalid_arg "Static.dir: max_file_bytes must be >= 0";
  let prefix =
    if prefix <> "" && prefix <> "/" && prefix.[0] <> '/'
    then "/" ^ prefix
    else prefix
  in
  fun ctx ->
    let req = Ax_core.Context.request ctx in
    let version = Ax_types.Request.version req in
    let raw_path = Ax_types.Request.Target.path (Ax_types.Request.target req) in
    let path =
      match String.index_opt raw_path '?' with
      | Some i -> String.sub raw_path 0 i
      | None -> raw_path
    in
    let method_ = Ax_types.Request.method_ req in
    if method_ <> Ax_types.Method.Get && method_ <> Ax_types.Method.Head
    then dir_method_not_allowed version
    else (
      match dir_rel prefix path with
      | None -> dir_error version Ax_types.Status.not_found "404 Not Found"
      | Some rel ->
        (match percent_decode rel with
         | None -> dir_error version Ax_types.Status.bad_request "400 Bad Request"
         | Some dec ->
           if traversal_bad dec
           then dir_error version Ax_types.Status.forbidden "403 Forbidden"
           else (
             let candidate =
               if dec = "" then real_root else Filename.concat real_root dec
             in
             (match realpath candidate with
              | None -> dir_error version Ax_types.Status.not_found "404 Not Found"
              | Some ct ->
                if not (contained real_root ct)
                then dir_error version Ax_types.Status.forbidden "403 Forbidden"
                else (
                  match stat_or_none ct with
                  | None -> dir_error version Ax_types.Status.not_found "404 Not Found"
                  | Some st ->
                    (match st.st_kind with
                     | Unix.S_REG ->
                       dir_serve_file max_file_bytes version method_
                         (Ax_types.Request.headers req) ct st cache_control
                     | Unix.S_DIR ->
                       dir_serve_index real_root max_file_bytes index version
                         method_ (Ax_types.Request.headers req) ct cache_control
                     | _ ->
                       dir_error version Ax_types.Status.forbidden "403 Forbidden"))))))
;;