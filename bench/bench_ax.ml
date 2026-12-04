open Ax

let micro_iters = 100_000
let tcp_iters = 5_000

(* ---------- 1. Router lookup: Simple vs Radix ---------- *)

let route_specs =
  [ Method.Get, "/health"
  ; Method.Get, "/metrics"
  ; Method.Get, "/api/v1/users"
  ; Method.Post, "/api/v1/users"
  ; Method.Get, "/api/v1/users/:id"
  ; Method.Put, "/api/v1/users/:id"
  ; Method.Delete, "/api/v1/users/:id"
  ; Method.Get, "/api/v1/users/:id/posts"
  ; Method.Post, "/api/v1/users/:id/posts"
  ; Method.Get, "/api/v1/orgs/:org/teams/:team/members"
  ; Method.Get, "/static/*"
  ; Method.Get, "/favicon.ico"
  ]
  @ List.init 39 (fun i -> Method.Get, Printf.sprintf "/api/v1/coll%d/:id" i)
;;

let probes =
  [| "/health"
   ; "/api/v1/coll19/77"
   ; "/api/v1/coll38/9"
   ; "/api/v1/users/12345"
   ; "/no/such/route/here"
  |]
;;

let probe_names = [| "early"; "middle"; "late"; "param"; "404" |]

let bench_router () =
  let simple = Ax_router.Simple.create () in
  let radix =
    List.fold_left
      (fun r (m, p) ->
         match Ax_router.Radix.add r m p 0 with
         | Ok r -> r
         | Error _ -> assert false)
      (Ax_router.Radix.create ())
      route_specs
  in
  List.iter (fun (m, p) -> ignore (Ax_router.Simple.add simple m p 0)) route_specs;
  Array.to_list
    (Array.mapi
       (fun i path ->
          let lookup kind =
            if kind = 0
            then ignore (Ax_router.Simple.lookup simple Method.Get path)
            else ignore (Ax_router.Radix.lookup radix Method.Get path)
          in
          [ Bench_harness.measure
              (Printf.sprintf "router.simple.%s" probe_names.(i))
              ~warmup:10_000
              ~iters:micro_iters
              (fun () -> lookup 0)
          ; Bench_harness.measure
              (Printf.sprintf "router.radix.%s" probe_names.(i))
              ~warmup:10_000
              ~iters:micro_iters
              (fun () -> lookup 1)
          ])
       probes)
  |> List.concat
  |> fun rows ->
  rows
  @ [ Bench_harness.measure
        "router.radix_hit"
        ~warmup:10_000
        ~iters:micro_iters
        (fun () -> ignore (Ax_router.Radix.lookup radix Method.Get "/api/v1/users/12345"))
    ; Bench_harness.measure
        "router.radix_miss"
        ~warmup:10_000
        ~iters:micro_iters
        (fun () -> ignore (Ax_router.Radix.lookup radix Method.Get "/no/such/route/here"))
    ]
;;

(* ---------- 2. HTTP/1.1 request parsing ---------- *)

let json_body =
  "{\"name\":\"bench-user\",\"email\":\"bench@example.com\",\"tags\":[\"alpha\",\"beta\",\"gamma\",\"delta\"],\"active\":true,\"score\":98.5,\"bio\":\"benchmark \
   payload padding to reach realistic POST body size for parser measurement\"}"
;;

let post_req =
  "POST /api/v1/users HTTP/1.1\r\n\
   Host: localhost\r\n\
   Content-Type: application/json\r\n\
   Content-Length: "
  ^ string_of_int (String.length json_body)
  ^ "\r\n\
     Accept: application/json\r\n\
     X-Req-Id: b1\r\n\
     X-Client: bench\r\n\
     X-Trace: t1\r\n\
     X-Tenant: t2\r\n\
     \r\n"
  ^ json_body
;;

let get_req = "GET /items/42?count=7 HTTP/1.1\r\nHost: localhost\r\nAccept: */*\r\n\r\n"

let bench_parse name req =
  let buf = Bytes.of_string req in
  let len = Bytes.length buf in
  Bench_harness.measure name ~warmup:10_000 ~iters:micro_iters (fun () ->
    let p = Ax_http1.Request_parser.create () in
    match Ax_http1.Request_parser.feed p ~buf ~off:0 ~len with
    | Ax_http1.Request_parser.Request _, _ -> ()
    | _ -> assert false)
;;

(* ---------- 3. HTTP/1.1 response serialization ---------- *)

let bench_serialize () =
  let body = "{\"id\":42,\"name\":\"bench\",\"items\":[1,2,3,4,5],\"ok\":true}" in
  let iobuf = Bytes.create 4096 in
  (* Response bodies are single-use (Body.take consumes), so each iteration
     builds a fresh response — measuring the full serialize path. *)
  let alloc =
    Bench_harness.measure
      "http1.serialize.alloc"
      ~warmup:10_000
      ~iters:micro_iters
      (fun () ->
         match
           Ax_http1.Response_serializer.serialize (Response.json ~status:Status.ok body)
         with
         | Ok _ -> ()
         | Error _ -> assert false)
  in
  let into =
    Bench_harness.measure
      "http1.serialize_into"
      ~warmup:10_000
      ~iters:micro_iters
      (fun () ->
         match
           Ax_http1.Response_serializer.serialize_into
             (Response.json ~status:Status.ok body)
             ~buf:iobuf
             ~off:0
             ~len:4096
         with
         | Ok _ -> ()
         | Error _ -> assert false)
  in
  [ alloc; into ]
;;

(* ---------- 4. In-memory pipeline: App.handle + middleware + extract ---------- *)

let bench_pipeline () =
  let app =
    App.create ()
    |> App.use (Logger.make ~sink:(fun _ -> ()) ())
    |> App.use (Cors.make ())
    |> App.get "/api/v1/users/:id" (fun ctx ->
      let id =
        match Ax_extract.Params.string "id" ctx with
        | Ok s -> s
        | Error _ -> "?"
      in
      let page =
        match Ax_extract.Query.int "page" ctx with
        | Ok n -> n
        | Error _ -> -1
      in
      Response.json
        ("{\"id\":\"" ^ id ^ "\",\"page\":" ^ string_of_int page ^ ",\"ok\":true}"))
  in
  let req =
    Request.get
      "/api/v1/users/42"
      ~query:"page=3"
      ~headers:(Headers.of_list_exn [ "host", "x" ])
  in
  Bench_harness.measure "pipeline.app_handle" ~warmup:10_000 ~iters:micro_iters (fun () ->
    ignore (App.handle app req))
;;

(* ---------- 4b. Connection feed+drain on the worker write slab ----------
   Mirrors [Io.Server]'s steady-state keep-alive loop: one reusable
   [Bytes.t] slab per "worker", [feed] + [read_out] drain per request. *)

let bench_connection_feed () =
  let app = App.create () |> App.get "/ping" (fun _ -> Response.text "pong") in
  let slab = Bytes.create 32768 in
  let conn = Ax_io.Connection.create ~write_slab:slab app in
  let req = Bytes.of_string "GET /ping HTTP/1.1\r\nHost: x\r\n\r\n" in
  let rlen = Bytes.length req in
  let out = Bytes.create 65536 in
  let drain () =
    while Ax_io.Connection.readable conn > 0 do
      ignore (Ax_io.Connection.read_out conn out ~off:0 ~len:(Bytes.length out))
    done
  in
  Ax_io.Connection.feed conn req ~off:0 ~len:rlen;
  drain ();
  Bench_harness.measure "io.connection_feed" ~warmup:10_000 ~iters:micro_iters (fun () ->
    Ax_io.Connection.feed conn req ~off:0 ~len:rlen;
    drain ())
;;

(* ---------- 5. Loopback TCP end-to-end ---------- *)

let rec find_sub s pat from =
  let n = String.length s
  and m = String.length pat in
  let rec go i =
    if i + m > n then -1 else if String.sub s i m = pat then i else go (i + 1)
  in
  go from
;;

let rec read_response fd buf =
  let s = Buffer.contents buf in
  let he = find_sub s "\r\n\r\n" 0 in
  if he < 0
  then (
    let tmp = Bytes.create 4096 in
    let n = Unix.read fd tmp 0 4096 in
    if n = 0 then assert false;
    Buffer.add_subbytes buf tmp 0 n;
    read_response fd buf)
  else (
    let clen =
      let p = find_sub s "content-length: " 0 in
      let e = find_sub s "\r\n" p in
      int_of_string (String.sub s (p + 16) (e - p - 16))
    in
    let total = he + 4 + clen in
    if String.length s < total
    then (
      let tmp = Bytes.create 4096 in
      let n = Unix.read fd tmp 0 (min 4096 (total - String.length s)) in
      if n = 0 then assert false;
      Buffer.add_subbytes buf tmp 0 n;
      read_response fd buf)
    else total)
;;

(* Bound every bench client socket so a stalled server or dropped
   packet fails fast with [Unix_error] instead of hanging [Thread.join]
   forever inside a blocking [Unix.read]/[Unix.write]. *)
let set_io_timeouts fd =
  Unix.setsockopt_float fd Unix.SO_RCVTIMEO 5.0;
  Unix.setsockopt_float fd Unix.SO_SNDTIMEO 5.0
;;

let bench_tcp () =
  match Ax_io.Listener.create ~host:"127.0.0.1" ~port:0 with
  | Error e -> failwith (Error.to_debug_string e)
  | Ok lst ->
    let port = Ax_io.Listener.port lst in
    let app =
      App.create ()
      |> App.get "/items/:id" (fun ctx ->
        let id =
          match Ax_extract.Params.string "id" ctx with
          | Ok s -> s
          | Error _ -> "?"
        in
        Response.text ("item " ^ id))
    in
    let server =
      Thread.create
        (fun () ->
           match Ax_io.Listener.accept lst with
           | Error _ -> Ax_io.Listener.close lst
           | Ok fd ->
             let conn = Ax_io.Connection.create app in
             let buf = Bytes.create 4096 in
             let rec loop () =
               match Unix.read fd buf 0 4096 with
               | 0 -> Unix.close fd
               | n ->
                 Ax_io.Connection.feed conn buf ~off:0 ~len:n;
                 let out = Bytes.create 65536 in
                 let rec drain () =
                   if Ax_io.Connection.readable conn > 0
                   then (
                     let k =
                       Ax_io.Connection.read_out conn out ~off:0 ~len:(Bytes.length out)
                     in
                     ignore (Unix.write fd out 0 k);
                     drain ())
                 in
                 drain ();
                 if Ax_io.Connection.state conn <> Ax_io.Connection.Closed
                 then loop ()
                 else Unix.close fd
             in
             loop ();
             Ax_io.Listener.close lst)
        ()
    in
    let cfd = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
    Unix.connect cfd (Unix.ADDR_INET (Unix.inet_addr_of_string "127.0.0.1", port));
    set_io_timeouts cfd;
    let req = "GET /items/7?x=1 HTTP/1.1\r\nHost: localhost\r\n\r\n" in
    let reqb = Bytes.of_string req in
    let r =
      Bench_harness.measure "tcp.loopback" ~warmup:500 ~iters:tcp_iters (fun () ->
        ignore (Unix.write cfd reqb 0 (Bytes.length reqb));
        let buf = Buffer.create 256 in
        ignore (read_response cfd buf))
    in
    Unix.close cfd;
    Thread.join server;
    [ r ]
;;

(* ---------- 5b. Concurrent multi-worker TCP ---------- *)

let client_run port reqs =
  let rec connect retry =
    let fd = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
    match
      try
        Unix.connect fd (Unix.ADDR_INET (Unix.inet_addr_of_string "127.0.0.1", port));
        true
      with
      | _ -> false
    with
    | true -> Some fd
    | false ->
      Unix.close fd;
      if retry <= 0
      then None
      else (
        Unix.sleepf 0.01;
        connect (retry - 1))
  in
  match connect 500 with
  | None -> 0
  | Some fd ->
    set_io_timeouts fd;
    let reqb = Bytes.of_string reqs in
    let ok = ref 0 in
    for _ = 1 to 1_000 do
      ignore (Unix.write fd reqb 0 (Bytes.length reqb));
      let buf = Buffer.create 256 in
      ignore (read_response fd buf);
      incr ok
    done;
    Unix.close fd;
    !ok
;;

let bench_tcp_concurrent () =
  let port =
    match Ax_io.Listener.create ~host:"127.0.0.1" ~port:0 with
    | Error e -> failwith (Error.to_debug_string e)
    | Ok l ->
      let p = Ax_io.Listener.port l in
      Ax_io.Listener.close l;
      p
  in
  let app =
    App.create ()
    |> App.get "/items/:id" (fun ctx ->
      let id =
        match Ax_extract.Params.string "id" ctx with
        | Ok s -> s
        | Error _ -> "?"
      in
      Response.text ("item " ^ id))
  in
  let stop = Atomic.make false in
  let cfg = { Ax_io.Server.default with host = "127.0.0.1"; port; workers = 4 } in
  let server =
    Thread.create
      (fun () ->
         ignore (Ax_io.Server.serve ~shutdown:(fun () -> Atomic.get stop) cfg app))
      ()
  in
  let req = "GET /items/7?x=1 HTTP/1.1\r\nHost: localhost\r\n\r\n" in
  let oks = Array.make 8 0 in
  let clients =
    Array.init 8 (fun i -> Thread.create (fun () -> oks.(i) <- client_run port req) ())
  in
  Gc.full_major ();
  let s0 = Gc.quick_stat () in
  let t0 = Unix.gettimeofday () in
  Array.iter Thread.join clients;
  let secs = Unix.gettimeofday () -. t0 in
  let s1 = Gc.quick_stat () in
  Atomic.set stop true;
  Thread.join server;
  let total = Array.fold_left ( + ) 0 oks in
  assert (total = 8_000);
  let iters = 8_000 in
  let words =
    Float.max
      0.0
      ((s1.Gc.minor_words -. s0.Gc.minor_words -. Bench_harness.baseline_overhead iters)
       /. float_of_int iters)
  in
  [ { Bench_harness.name = "tcp.concurrent_4w"
    ; iterations = iters
    ; seconds = secs
    ; ops_per_sec = float_of_int iters /. secs
    ; ns_per_op = secs *. 1e9 /. float_of_int iters
    ; words_per_op = words
    }
  ]
;;

(* ---------- 5c. Poller readiness latency ----------
   Socketpair ping-pong: write one byte, wait for read readiness,
   drain. Run under AX_POLLER=epoll|poll to compare backends; the
   selected backend is printed with the latency distribution. *)

let extra_lines = ref []

let bench_poller () =
  let iters = 20_000 in
  let warmup = 1_000 in
  let a, b = Unix.socketpair Unix.PF_UNIX Unix.SOCK_STREAM 0 in
  let p = Io.Poller.create () ~max_events:16 in
  Io.Poller.add p b ~id:1 ~read:true ~write:false;
  let wbuf = Bytes.make 1 'x' in
  let rbuf = Bytes.create 1 in
  let lat = Array.make iters 0.0 in
  let idx = ref 0 in
  let op () =
    ignore (Unix.write a wbuf 0 1);
    let t0 = Unix.gettimeofday () in
    let n = Io.Poller.wait p ~timeout_ms:5000 in
    lat.(!idx) <- (Unix.gettimeofday () -. t0) *. 1e9;
    incr idx;
    assert (n >= 1);
    ignore (Unix.read b rbuf 0 1)
  in
  for _ = 1 to warmup do
    op ()
  done;
  idx := 0;
  Gc.full_major ();
  let overhead = Bench_harness.baseline_overhead iters in
  let s0 = Gc.quick_stat () in
  let t0 = Unix.gettimeofday () in
  for _ = 1 to iters do
    op ()
  done;
  let secs = Unix.gettimeofday () -. t0 in
  let s1 = Gc.quick_stat () in
  let words =
    Float.max
      0.0
      ((s1.Gc.minor_words -. s0.Gc.minor_words -. overhead) /. float_of_int iters)
  in
  let sorted = Array.sub lat 0 iters in
  Array.sort compare sorted;
  let pct q = sorted.(min (iters - 1) (iters * q / 100)) in
  extra_lines
  := Printf.sprintf
       "poller.wait backend=%s iters=%d latency_ns: min=%.0f p50=%.0f p99=%.0f max=%.0f"
       (Io.Poller.backend_name p)
       iters
       sorted.(0)
       (pct 50)
       (pct 99)
       sorted.(iters - 1)
     :: !extra_lines;
  Io.Poller.close p;
  Unix.close a;
  Unix.close b;
  [ { Bench_harness.name = "poller.wait"
    ; iterations = iters
    ; seconds = secs
    ; ops_per_sec = float_of_int iters /. secs
    ; ns_per_op = secs *. 1e9 /. float_of_int iters
    ; words_per_op = words
    }
  ]
;;

(* ---------- 5d. WebSocket frame decoder ---------- *)

let bench_ws_decoder () =
  let payload = String.make 256 'x' in
  let frame =
    Bytes.of_string
      (Ws.Frame.encode_masked_client_frame ~opcode:0x1 ~fin:true ~payload ())
  in
  let flen = Bytes.length frame in
  let d = Ws.Decoder.create ~require_mask:true () in
  [ Bench_harness.measure "ws.decoder_feed" ~warmup:10_000 ~iters:micro_iters (fun () ->
      match Ws.Decoder.feed d frame ~off:0 ~len:flen with
      | Ok _ -> ()
      | Error _ -> assert false)
  ]
;;

(* ---------- 5e. RPC typed response decoding ---------- *)

let bench_rpc_decode () =
  let proc =
    Ax_rpc.query "bench_ping" ~input:Ax_rpc.unit ~output:Ax_rpc.int (fun _ () -> Ok 42)
  in
  [ Bench_harness.measure
      "rpc.decode_response"
      ~warmup:10_000
      ~iters:micro_iters
      (fun () ->
         match Ax_rpc.Client.decode_response proc ~status:200 ~body:"42" with
         | Ok _ -> ()
         | Error _ -> assert false)
  ]
;;

(* ---------- main ---------- *)

let contains_sub s sub = find_sub s sub 0 >= 0

let bench_groups () =
  [ "router", bench_router
  ; ( "http1.parse"
    , fun () ->
        [ bench_parse "http1.parse_get" get_req; bench_parse "http1.parse_post" post_req ]
    )
  ; "http1.serialize", bench_serialize
  ; ("pipeline", fun () -> [ bench_pipeline () ])
  ; ("io.feed", fun () -> [ bench_connection_feed () ])
  ; "tcp.loopback", bench_tcp
  ; "tcp.concurrent", bench_tcp_concurrent
  ; "poller", bench_poller
  ; "ws.decoder", bench_ws_decoder
  ; "rpc.decode", bench_rpc_decode
  ]
;;

let is_tcp_group label = String.length label >= 4 && String.sub label 0 4 = "tcp."

let usage () =
  Printf.eprintf "usage: bench_ax.exe [--micro] [substring ...]\n";
  Printf.eprintf
    "  --micro      skip TCP benchmarks (router/http1/pipeline/poller only)\n";
  Printf.eprintf
    "  substring    keep only benchmarks whose name contains every substring\n";
  exit 2
;;

let () =
  let micro = ref false in
  let substrs = ref [] in
  Array.iteri
    (fun i a ->
       if i = 0
       then ()
       else if a = "--micro"
       then micro := true
       else if String.length a >= 2 && a.[0] = '-' && a.[1] = '-'
       then (
         Printf.eprintf "bench_ax: unknown flag %s\n" a;
         usage ())
       else substrs := a :: !substrs)
    Sys.argv;
  let results =
    bench_groups ()
    |> List.filter (fun (label, _) -> (not !micro) || not (is_tcp_group label))
    |> List.concat_map (fun (_, run) -> run ())
    |> List.filter (fun r ->
      List.for_all (fun s -> contains_sub r.Bench_harness.name s) !substrs)
  in
  Bench_harness.print_table results;
  if List.exists (fun r -> contains_sub r.Bench_harness.name "poller.wait") results
  then List.iter print_endline !extra_lines
;;
