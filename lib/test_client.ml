type client =
  { app : Ax_core.App.t
  ; mutable jar : (string * string) list
  }

let client app = { app; jar = [] }
let cookies c = List.rev c.jar
let clear_cookies c = c.jar <- []

(* Splits [target] on the first ['?'] into (path, query-option). *)
let split_target target =
  match String.index_opt target '?' with
  | None -> target, None
  | Some i ->
    let path = String.sub target 0 i in
    let query = String.sub target (i + 1) (String.length target - i - 1) in
    path, Some query
;;

let header_pairs headers =
  match headers with
  | Some l -> l
  | None -> []
;;

let build_headers pairs = Ax_types.Headers.of_list_exn pairs

let build_body = function
  | Some b -> b
  | None -> Ax_types.Body.empty
;;

let build_request method_ target pairs body_t =
  let path, query = split_target target in
  let target_t = Ax_types.Request.Target.make ?query path in
  Ax_types.Request.make
    method_
    target_t
    Ax_types.Version.Http11
    (build_headers pairs)
    body_t
;;

let dispatch app req = Ax_core.App.handle app req

(* ---------- cookie jar ---------- *)

let trim s =
  let is_ws c = c = ' ' || c = '\t' in
  let b = ref 0
  and e = ref (String.length s) in
  while !b < !e && is_ws s.[!b] do
    incr b
  done;
  while !e > !b && is_ws s.[!e - 1] do
    decr e
  done;
  String.sub s !b (!e - !b)
;;

(* Parses one [Set-Cookie] header value into (name, value, attrs). *)
let parse_set_cookie value =
  let semi = String.index_opt value ';' in
  let pair_part =
    match semi with
    | None -> value
    | Some i -> String.sub value 0 i
  in
  let attrs =
    match semi with
    | None -> ""
    | Some i -> String.sub value (i + 1) (String.length value - i - 1)
  in
  let eq = String.index_opt pair_part '=' in
  match eq with
  | None -> None
  | Some i ->
    let name = trim (String.sub pair_part 0 i) in
    let cookie_val =
      trim (String.sub pair_part (i + 1) (String.length pair_part - i - 1))
    in
    Some (name, cookie_val, attrs)
;;

let attr_max_age_zero attrs =
  let lowered = String.lowercase_ascii attrs in
  let rec scan pos =
    match String.index_from_opt lowered pos ';' with
    | None -> check_seg (String.sub lowered pos (String.length lowered - pos))
    | Some i ->
      let seg = String.sub lowered pos (i - pos) in
      check_seg seg || scan (i + 1)
  and check_seg seg =
    let seg = trim seg in
    String.length seg >= 8
    && String.sub seg 0 8 = "max-age="
    &&
    let v = trim (String.sub seg 8 (String.length seg - 8)) in
    v = "0"
  in
  scan 0
;;

let jar_delete jar name = List.filter (fun (k, _) -> k <> name) jar
let jar_set jar name value = (name, value) :: jar_delete jar name

let update_jar c resp =
  let set_cookies =
    Ax_types.Headers.get_all (Ax_types.Response.headers resp) "set-cookie"
  in
  List.iter
    (fun sc ->
       match parse_set_cookie sc with
       | None -> ()
       | Some (name, value, attrs) ->
         if name <> "" && (value = "" || attr_max_age_zero attrs)
         then c.jar <- jar_delete c.jar name
         else if name <> ""
         then c.jar <- jar_set c.jar name value)
    set_cookies
;;

(* Parses a [Cookie] request header value into (name, value) pairs. *)
let parse_cookie_header value =
  let parts = if value = "" then [] else String.split_on_char ';' value in
  List.filter_map
    (fun part ->
       let part = trim part in
       match String.index_opt part '=' with
       | None -> None
       | Some i ->
         Some
           ( trim (String.sub part 0 i)
           , trim (String.sub part (i + 1) (String.length part - i - 1)) ))
    parts
;;

let serialize_cookie_pairs pairs =
  String.concat "; " (List.map (fun (k, v) -> k ^ "=" ^ v) pairs)
;;

(* Merges jar entries with explicit cookie pairs; explicit wins per name. *)
let merge_cookies jar explicit_value =
  let explicit =
    match explicit_value with
    | None -> []
    | Some v -> parse_cookie_header v
  in
  let merged = List.fold_left (fun acc (k, v) -> jar_set acc k v) jar explicit in
  if merged = [] then None else Some (serialize_cookie_pairs merged)
;;

let is_cookie_header (name, _) = String.lowercase_ascii (String.trim name) = "cookie"

let send ?headers ?body c method_ target =
  let pairs = header_pairs headers in
  let explicit_cookie =
    List.find_map (fun (n, v) -> if is_cookie_header (n, v) then Some v else None) pairs
  in
  let without_cookie = List.filter (fun p -> not (is_cookie_header p)) pairs in
  let cookie_pairs =
    match merge_cookies c.jar explicit_cookie with
    | Some s -> ("cookie", s) :: without_cookie
    | None -> without_cookie
  in
  let req = build_request method_ target cookie_pairs (build_body body) in
  let resp = dispatch c.app req in
  update_jar c resp;
  resp
;;

let request ?headers ?body app method_ target =
  let pairs = header_pairs headers in
  let req = build_request method_ target pairs (build_body body) in
  dispatch app req
;;

(* ---------- verb helpers ---------- *)

let get ?headers c target = send ?headers c Ax_types.Method.Get target
let delete ?headers c target = send ?headers c Ax_types.Method.Delete target

(* ---------- form / json bodies ---------- *)

let unreserved c =
  (c >= 'A' && c <= 'Z')
  || (c >= 'a' && c <= 'z')
  || (c >= '0' && c <= '9')
  || c = '-'
  || c = '_'
  || c = '.'
  || c = '~'
;;

let pct_encode s =
  let b = Buffer.create (String.length s) in
  String.iter
    (fun c ->
       if unreserved c
       then Buffer.add_char b c
       else Buffer.add_string b (Printf.sprintf "%%%02X" (Char.code c)))
    s;
  Buffer.contents b
;;

let has_content_type pairs =
  List.exists
    (fun (n, _) -> String.lowercase_ascii (String.trim n) = "content-type")
    pairs
;;

let with_content_type pairs ct =
  if has_content_type pairs then pairs else ("content-type", ct) :: pairs
;;

let form_encode fields =
  String.concat "&" (List.map (fun (k, v) -> pct_encode k ^ "=" ^ pct_encode v) fields)
;;

let post_json ?headers c target body =
  let pairs = with_content_type (header_pairs headers) "application/json" in
  send ~headers:pairs ~body:(Ax_types.Body.of_string body) c Ax_types.Method.Post target
;;

let put_json ?headers c target body =
  let pairs = with_content_type (header_pairs headers) "application/json" in
  send ~headers:pairs ~body:(Ax_types.Body.of_string body) c Ax_types.Method.Put target
;;

let post_form ?headers c target fields =
  let pairs =
    with_content_type (header_pairs headers) "application/x-www-form-urlencoded"
  in
  send
    ~headers:pairs
    ~body:(Ax_types.Body.of_string (form_encode fields))
    c
    Ax_types.Method.Post
    target
;;

(* ---------- In-memory WebSocket client ---------- *)

let ws_request path =
  Ax_types.Request.get
    path
    ~headers:
      (Ax_types.Headers.of_list_exn
         [ "host", "localhost"
         ; "upgrade", "websocket"
         ; "connection", "Upgrade"
         ; "sec-websocket-version", "13"
         ; "sec-websocket-key", "dGhlIHNhbXBsZSBub25jZQ=="
         ])
;;

let fd_read buf off len fd =
  let rec go acc =
    if acc > 0
    then acc
    else (
      match Unix.read fd buf off len with
      | 0 -> 0
      | n -> go n
      | exception Unix.Unix_error _ -> 0)
  in
  go 0
;;

let fd_write_all fd s =
  let b = Bytes.of_string s in
  let len = Bytes.length b in
  let rec go off =
    if off < len
    then (
      let n = Unix.write fd b off (len - off) in
      go (off + n))
  in
  go 0
;;

type ws_client =
  { fd : Unix.file_descr
  ; decoder : Ax_ws.Decoder.t
  ; events : Ax_ws.Types.event Queue.t
  ; mutable closed : bool
  }

let ws_connect ?(path = "/ws") app =
  let resp = Ax_core.App.handle app (ws_request path) in
  if Ax_types.Status.code (Ax_types.Response.status resp) <> 101
  then failwith "Ax.Test.ws_connect: handshake failed";
  match Ax_types.Response.upgrade_handler resp with
  | None -> failwith "Ax.Test.ws_connect: no upgrade handler"
  | Some handler ->
    let srv_fd, cli_fd = Unix.socketpair Unix.PF_UNIX Unix.SOCK_STREAM 0 in
    let transport =
      { Ax_types.Response.read = (fun buf off len -> fd_read buf off len srv_fd)
      ; write = (fun s -> fd_write_all srv_fd s)
      ; close = (fun () -> Unix.close srv_fd)
      }
    in
    ignore (Thread.create (fun () -> handler transport) ());
    { fd = cli_fd
    ; decoder = Ax_ws.Decoder.create ~require_mask:false ()
    ; events = Queue.create ()
    ; closed = false
    }
;;

let ws_send_frame c opcode payload =
  fd_write_all c.fd (Ax_ws.Frame.encode_masked_client_frame ~opcode ~fin:true ~payload ())
;;

let ws_send_text c s = ws_send_frame c 0x1 s
let ws_ping ?(payload = "") c () = ws_send_frame c 0x9 payload

let ws_close c =
  if not c.closed
  then (
    ws_send_frame c 0x8 "";
    Unix.shutdown c.fd Unix.SHUTDOWN_SEND;
    c.closed <- true)
;;

let ws_fill c =
  if Queue.is_empty c.events && not c.closed
  then (
    let buf = Bytes.create 4096 in
    match Unix.read c.fd buf 0 4096 with
    | 0 -> c.closed <- true
    | n ->
      (match Ax_ws.Decoder.feed c.decoder buf ~off:0 ~len:n with
       | Ok evs -> List.iter (fun e -> Queue.add e c.events) evs
       | Error _ -> c.closed <- true))
;;

let ws_recv c =
  let rec loop () =
    ws_fill c;
    if Queue.is_empty c.events
    then if c.closed then None else loop ()
    else Some (Queue.pop c.events)
  in
  loop ()
;;
