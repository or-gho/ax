let fnv1a64 s =
  let h = ref 0xcbf29ce484222325L in
  let prime = 0x100000001b3L in
  for i = 0 to String.length s - 1 do
    h := Int64.mul (Int64.logxor !h (Int64.of_int (Char.code s.[i]))) prime
  done;
  !h
;;

let make_tag ?(weak = false) digest =
  let hex = Printf.sprintf "%016Lx" digest in
  let tag = (if weak then "W/\"" else "\"") ^ hex ^ "\"" in
  (* Airlock: emitted tags are always well-formed quoted entity-tags. *)
  assert (String.length tag >= 4 && tag.[String.length tag - 1] = '"');
  tag
;;

(* RFC 9110 weak comparison: strip an optional [W/] prefix and optional
   whitespace, then compare the remaining quoted opaque-tag text. *)
let norm_tag s =
  let s = String.trim s in
  if String.length s >= 2 && String.sub s 0 2 = "W/"
  then String.sub s 2 (String.length s - 2)
  else s
;;

let if_none_match etag_value req_headers =
  match Ax_types.Headers.get_all req_headers "if-none-match" with
  | [] -> false
  | values ->
    let ours = norm_tag etag_value in
    let candidates = List.concat_map (fun v -> String.split_on_char ',' v) values in
    List.exists
      (fun c ->
         let n = norm_tag c in
         n = "*" || n = ours)
      candidates
;;

let status_not_modified =
  match Ax_types.Status.of_int 304 with
  | Some s -> s
  | None -> assert false
;;

(* 304 keeps only representation metadata; body and entity headers
   ([content-length], [content-type], ...) are dropped. *)
let preserved = [ "etag"; "cache-control"; "vary"; "expires"; "last-modified" ]

let not_modified resp =
  let fields =
    Ax_types.Headers.fold
      (fun acc n v ->
         if List.mem (String.lowercase_ascii n) preserved then (n, v) :: acc else acc)
      []
      (Ax_types.Response.headers resp)
  in
  Ax_types.Response.make
    ~version:(Ax_types.Response.version resp)
    status_not_modified
    (Ax_types.Headers.of_list_exn (List.rev fields))
    Ax_types.Body.empty
;;

let cacheable resp =
  let code = Ax_types.Status.code (Ax_types.Response.status resp) in
  code >= 200 && code < 300 && not (Ax_types.Body.is_stream (Ax_types.Response.body resp))
;;

let layer ?(weak = false) () inner ctx =
  let req = Ax_core.Context.request ctx in
  match Ax_types.Request.method_ req with
  | Ax_types.Method.Get | Ax_types.Method.Head ->
    let resp = inner ctx in
    if not (cacheable resp)
    then resp
    else (
      let resp =
        if Ax_types.Headers.mem (Ax_types.Response.headers resp) "etag"
        then resp
        else (
          let tag =
            make_tag
              ~weak
              (fnv1a64 (Ax_types.Body.contents (Ax_types.Response.body resp)))
          in
          Ax_types.Response.with_header "etag" tag resp)
      in
      match Ax_types.Headers.get (Ax_types.Response.headers resp) "etag" with
      | Some ev when if_none_match ev (Ax_types.Request.headers req) -> not_modified resp
      | _ -> resp)
  | _ -> inner ctx
;;

let default = layer ()
