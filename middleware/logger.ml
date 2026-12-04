(* [(0.0ms)]..[(99.9ms)] rendered once: the common case becomes an array
   lookup instead of float formatting and string concatenation. The table
   is deliberately wide so the concatenating fallback is unreachable in
   practice, keeping per-request allocation deterministic. *)
let ms_fragments =
  Array.init 1000 (fun i ->
    "(" ^ string_of_int (i / 10) ^ "." ^ string_of_int (i mod 10) ^ "ms)")
;;

let ms_fragment tenths =
  if tenths >= 0 && tenths < 1000
  then ms_fragments.(tenths)
  else "(" ^ string_of_int (tenths / 10) ^ "." ^ string_of_int (tenths mod 10) ^ "ms)"
;;

(* Common statuses render as static strings; anything else falls back
   to [string_of_int]. *)
let status_str = function
  | 200 -> "200"
  | 201 -> "201"
  | 204 -> "204"
  | 301 -> "301"
  | 302 -> "302"
  | 400 -> "400"
  | 401 -> "401"
  | 403 -> "403"
  | 404 -> "404"
  | 405 -> "405"
  | 500 -> "500"
  | 502 -> "502"
  | 503 -> "503"
  | n -> string_of_int n
;;

(* Single exact-sized allocation for the whole log line; [b] is never
   mutated or aliased after [unsafe_to_string]. *)
let log_line meth path query frag code =
  let q_len = if query = "" then 0 else String.length query + 1 in
  let total =
    String.length meth
    + 1
    + String.length path
    + q_len
    + 4
    + String.length code
    + 1
    + String.length frag
  in
  let b = Bytes.create total in
  let lm = String.length meth in
  Bytes.blit_string meth 0 b 0 lm;
  Bytes.set b lm ' ';
  let lp = lm + 1 in
  Bytes.blit_string path 0 b lp (String.length path);
  let p2 = lp + String.length path in
  let p3 =
    if q_len > 0
    then (
      Bytes.set b p2 '?';
      Bytes.blit_string query 0 b (p2 + 1) (String.length query);
      p2 + q_len)
    else p2
  in
  Bytes.blit_string " -> " 0 b p3 4;
  let p4 = p3 + 4 in
  let lc = String.length code in
  Bytes.blit_string code 0 b p4 lc;
  let p5 = p4 + lc in
  Bytes.set b p5 ' ';
  Bytes.blit_string frag 0 b (p5 + 1) (String.length frag);
  Bytes.unsafe_to_string b
;;

let make ?(sink : string -> unit = print_endline) () =
  fun inner ctx ->
  let req = Ax_core.Context.request ctx in
  let target = Ax_types.Request.target req in
  let meth = Ax_types.Method.to_string (Ax_types.Request.method_ req) in
  let path = Ax_types.Request.Target.path target in
  let query = Ax_types.Request.Target.query target in
  let t0 = Unix.gettimeofday () in
  let resp = inner ctx in
  let elapsed_ms = (Unix.gettimeofday () -. t0) *. 1000.0 in
  (* [%.1f]-equivalent rendering without [Printf.sprintf]: tenths of a
       millisecond as plain ints (elapsed is never negative). *)
  let tenths = int_of_float ((elapsed_ms *. 10.) +. 0.5) in
  let frag = ms_fragment tenths in
  let code = status_str (Ax_types.Status.code (Ax_types.Response.status resp)) in
  let line = log_line meth path query frag code in
  (try sink line with
   | _ -> ());
  resp
;;

type entry =
  { method_ : Ax_types.Method.t
  ; path : string
  ; status : int
  ; duration_us : int
  ; request_id : string option
  ; response_bytes : int option
  }

(* Escapes logfmt-unsafe characters in an untrusted value: backslash and
   quote get backslash escapes, CR/LF/NUL and other C0/DEL bytes become
   visible escapes or [?], so a forged value cannot inject a newline. *)
let escape_value s =
  let b = Buffer.create (String.length s) in
  String.iter
    (fun c ->
       match c with
       | '\\' -> Buffer.add_string b "\\\\"
       | '"' -> Buffer.add_string b "\\\""
       | '\n' -> Buffer.add_string b "\\n"
       | '\r' -> Buffer.add_string b "\\r"
       | '\000' -> Buffer.add_string b "\\0"
       | c when Char.code c < 0x20 || Char.code c = 0x7F -> Buffer.add_char b '?'
       | c -> Buffer.add_char b c)
    s;
  Buffer.contents b
;;

(* logfmt quoting: bare values stay bare; values needing escapes or
   containing whitespace are wrapped in double quotes. *)
let fmt_value v =
  let e = escape_value v in
  if e = "" || String.contains e ' ' || String.contains e '"' then "\"" ^ e ^ "\"" else e
;;

let format_entry e =
  let request_id =
    match e.request_id with
    | Some v -> fmt_value v
    | None -> "-"
  in
  let bytes =
    match e.response_bytes with
    | Some n -> string_of_int n
    | None -> "-"
  in
  "method="
  ^ Ax_types.Method.to_string e.method_
  ^ " path="
  ^ fmt_value e.path
  ^ " status="
  ^ string_of_int e.status
  ^ " duration_us="
  ^ string_of_int e.duration_us
  ^ " request_id="
  ^ request_id
  ^ " bytes="
  ^ bytes
;;

let structured ~on_entry inner ctx =
  let req = Ax_core.Context.request ctx in
  let t0 = Unix.gettimeofday () in
  let resp = inner ctx in
  (* Wall clock can step backwards; clamp so [duration_us] never goes
     negative (postcondition: >= 0). *)
  let duration_us = max 0 (int_of_float (((Unix.gettimeofday () -. t0) *. 1e6) +. 0.5)) in
  let request_id =
    match Ax_types.Headers.get (Ax_types.Response.headers resp) "x-request-id" with
    | Some _ as v -> v
    | None -> Ax_types.Headers.get (Ax_types.Request.headers req) "x-request-id"
  in
  let response_bytes =
    let body = Ax_types.Response.body resp in
    if Ax_types.Body.is_stream body then None else Some (Ax_types.Body.length body)
  in
  let entry =
    { method_ = Ax_types.Request.method_ req
    ; path = Ax_types.Request.Target.path (Ax_types.Request.target req)
    ; status = Ax_types.Status.code (Ax_types.Response.status resp)
    ; duration_us
    ; request_id
    ; response_bytes
    }
  in
  (try on_entry entry with
   | _ -> ());
  resp
;;
