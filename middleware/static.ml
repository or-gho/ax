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
  | ".woff2" -> "font/woff2"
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
