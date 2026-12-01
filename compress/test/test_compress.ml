open Ax_types
open Ax_core

(* ---------- helpers ---------- *)

let headers l =
  match Headers.of_list l with
  | Ok h -> h
  | Error e -> failwith e
;;

let empty_params = Ax_router.Params.empty

let mk_ctx m path query req_headers body rp =
  let req =
    Request.make m (Request.Target.make path ~query) Version.Http11 req_headers body
  in
  Context.create req rp
;;

let status_code resp = Status.code (Response.status resp)

let resp_body resp =
  match Body.take (Response.body resp) with
  | Some s -> s
  | None -> "<taken>"
;;

let rh resp name = Headers.get (Response.headers resp) name

let opt = function
  | Some s -> s
  | None -> "<none>"
;;

let inflate s =
  let n = String.length s in
  let pos = ref 0 in
  let out = Buffer.create ((n * 4) + 64) in
  Zlib.uncompress
    ~header:true
    (fun buf ->
       let k = min (Bytes.length buf) (n - !pos) in
       if k > 0 then Bytes.blit_string s !pos buf 0 k;
       pos := !pos + k;
       k)
    (fun buf len -> Buffer.add_subbytes out buf 0 len);
  Buffer.contents out
;;

(* ---------- snapshot tests ---------- *)

let%expect_test "compress honors threshold, accept-encoding, and strips stale headers" =
  let big = String.make 1500 'a' in
  let inner _ =
    Response.make
      Status.ok
      (headers [ "content-type", "text/plain"; "content-length", "1500" ])
      (Body.of_string big)
  in
  let mw = Compress.make ~min_bytes:1024 () in
  let ctx_big =
    mk_ctx
      Method.Get
      "/"
      ""
      (headers [ "accept-encoding", "deflate" ])
      Body.empty
      empty_params
  in
  let resp = mw inner ctx_big in
  let compressed = resp_body resp in
  Printf.printf
    "big: status=%d ce=%s cl=%s len=%d roundtrip=%b\n"
    (status_code resp)
    (opt (rh resp "content-encoding"))
    (opt (rh resp "content-length"))
    (String.length compressed)
    (inflate compressed = big);
  let small_inner _ =
    Response.make Status.ok Headers.empty (Body.of_string (String.make 100 'b'))
  in
  let ctx_small =
    mk_ctx
      Method.Get
      "/"
      ""
      (headers [ "accept-encoding", "deflate" ])
      Body.empty
      empty_params
  in
  let resp2 = mw small_inner ctx_small in
  Printf.printf
    "small: ce=%s len=%d\n"
    (opt (rh resp2 "content-encoding"))
    (String.length (resp_body resp2));
  let ctx_noae = mk_ctx Method.Get "/" "" Headers.empty Body.empty empty_params in
  let resp3 = mw inner ctx_noae in
  Printf.printf
    "no-accept: ce=%s len=%d\n"
    (opt (rh resp3 "content-encoding"))
    (String.length (resp_body resp3));
  [%expect
    {|
    big: status=200 ce=deflate cl=<none> len=20 roundtrip=true
    small: ce=<none> len=100
    no-accept: ce=<none> len=1500
    |}]
;;
