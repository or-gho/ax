open Ax_core
open Ax_types

(* ---------- helpers ---------- *)

let mk_app () =
  let app = App.create () in
  let app =
    App.get
      "/ping"
      (fun _ -> Response.make Status.ok Headers.empty (Body.of_string "pong"))
      app
  in
  let app =
    App.get
      "/users/:id"
      (fun ctx ->
         let id =
           match Context.param ctx "id" with
           | Some s -> s
           | None -> "?"
         in
         Response.make Status.ok Headers.empty (Body.of_string ("user=" ^ id)))
      app
  in
  app
;;

let drain_all conn =
  let buf = Bytes.create 65536 in
  let acc = Buffer.create 4096 in
  let rec loop () =
    if Ax_io.Connection.readable conn > 0
    then (
      let n = Ax_io.Connection.read_out conn buf ~off:0 ~len:(Bytes.length buf) in
      Buffer.add_subbytes acc buf 0 n;
      loop ())
  in
  loop ();
  Buffer.contents acc
;;

(* ---------- snapshot tests ---------- *)

let%expect_test "buffers read/consume/compact lifecycle" =
  let b = Ax_io.Buffers.create 8 in
  let w = Bytes.of_string "abcdef" in
  Printf.printf
    "w1=%d len=%d writable=%d cap=%d\n"
    (Ax_io.Buffers.write b w ~off:0 ~len:6)
    (Ax_io.Buffers.length b)
    (Ax_io.Buffers.writable b)
    (Ax_io.Buffers.capacity b);
  let tmp = Bytes.create 4 in
  Printf.printf "peek=%d\n" (Ax_io.Buffers.read b tmp ~off:0 ~len:4);
  Ax_io.Buffers.consume b 4;
  Printf.printf
    "after consume len=%d writable=%d\n"
    (Ax_io.Buffers.length b)
    (Ax_io.Buffers.writable b);
  ignore (Ax_io.Buffers.write b w ~off:0 ~len:6);
  Printf.printf
    "refill len=%d writable=%d\n"
    (Ax_io.Buffers.length b)
    (Ax_io.Buffers.writable b);
  Ax_io.Buffers.compact b;
  Printf.printf
    "compact len=%d writable=%d\n"
    (Ax_io.Buffers.length b)
    (Ax_io.Buffers.writable b);
  Printf.printf "snapshot=%S\n" (Bytes.to_string (Ax_io.Buffers.to_bytes b));
  Ax_io.Buffers.clear b;
  Printf.printf
    "clear len=%d writable=%d\n"
    (Ax_io.Buffers.length b)
    (Ax_io.Buffers.writable b);
  [%expect
    {|
    w1=6 len=0 writable=8 cap=8
    peek=4
    after consume len=2 writable=6
    refill len=8 writable=0
    compact len=8 writable=0
    snapshot="efabcdef"
    clear len=0 writable=8
    |}]
;;

let%expect_test "connection keep-alive sequential requests" =
  let conn = Ax_io.Connection.create (mk_app ()) in
  let r1 = "GET /ping HTTP/1.1\r\nHost: x\r\n\r\n" in
  Ax_io.Connection.feed conn (Bytes.of_string r1) ~off:0 ~len:(String.length r1);
  Printf.printf
    "after r1 state=%s readable=%d\n"
    (match Ax_io.Connection.state conn with
     | Ax_io.Connection.Reading_head -> "Reading_head"
     | Ax_io.Connection.Reading_body -> "Reading_body"
     | Ax_io.Connection.Handling -> "Handling"
     | Ax_io.Connection.Writing -> "Writing"
     | Ax_io.Connection.Streaming -> "Streaming"
     | Ax_io.Connection.Keep_alive -> "Keep_alive"
     | Ax_io.Connection.Closing -> "Closing"
     | Ax_io.Connection.Upgraded -> "Upgraded"
     | Ax_io.Connection.Closed -> "Closed")
    (Ax_io.Connection.readable conn);
  let out1 = drain_all conn in
  Printf.printf
    "resp1 head=%S state=%s\n"
    (String.sub out1 0 15)
    (match Ax_io.Connection.state conn with
     | Ax_io.Connection.Keep_alive -> "Keep_alive"
     | _ -> "other");
  let r2 = "GET /users/7 HTTP/1.1\r\nHost: x\r\n\r\n" in
  Ax_io.Connection.feed conn (Bytes.of_string r2) ~off:0 ~len:(String.length r2);
  let out2 = drain_all conn in
  Printf.printf
    "resp2 head=%S body=%S\n"
    (String.sub out2 0 15)
    (try
       let i = String.rindex out2 '\n' in
       String.trim (String.sub out2 (i + 1) (String.length out2 - i - 1))
     with
     | _ -> "?");
  [%expect
    {|
    after r1 state=Writing readable=79
    resp1 head="HTTP/1.1 200 OK" state=other
    resp2 head="HTTP/1.1 200 OK" body="user=7"
    |}]
;;

let%expect_test "connection pipelined requests answered in order" =
  let conn = Ax_io.Connection.create (mk_app ()) in
  let r1 = "GET /ping HTTP/1.1\r\nHost: x\r\n\r\n" in
  let r2 = "GET /users/9 HTTP/1.1\r\nHost: x\r\n\r\n" in
  let both = r1 ^ r2 in
  Ax_io.Connection.feed conn (Bytes.of_string both) ~off:0 ~len:(String.length both);
  let out = drain_all conn in
  let count = ref 0 in
  let pos = ref 0 in
  while !pos + 8 <= String.length out do
    if String.sub out !pos 8 = "HTTP/1.1" then incr count;
    incr pos
  done;
  Printf.printf
    "responses=%d order_ok=%b\n"
    !count
    (String.length out > 0
     && String.sub out 0 8 = "HTTP/1.1"
     &&
     let i = String.index_from_opt out 8 'H' in
     match i with
     | Some j -> String.sub out j 8 = "HTTP/1.1"
     | None -> false);
  [%expect {| responses=2 order_ok=true |}]
;;

let%expect_test "malformed bytes produce 400 and close" =
  let conn = Ax_io.Connection.create (mk_app ()) in
  let bad = "GARBAGE\r\n\r\n" in
  Ax_io.Connection.feed conn (Bytes.of_string bad) ~off:0 ~len:(String.length bad);
  Printf.printf
    "state=%s error=%s\n"
    (match Ax_io.Connection.state conn with
     | Ax_io.Connection.Closing -> "Closing"
     | _ -> "other")
    (match Ax_io.Connection.error conn with
     | Some e -> Ax_types.Error.kind e
     | None -> "none");
  let out = drain_all conn in
  Printf.printf
    "status_line=%S final_state=%s\n"
    (String.sub out 0 15)
    (match Ax_io.Connection.state conn with
     | Ax_io.Connection.Closed -> "Closed"
     | _ -> "other");
  [%expect
    {|
    state=Closing error=malformed_request
    status_line="HTTP/1.1 400 Ba" final_state=Closed
    |}]
;;

(* ---------- QCheck properties ---------- *)

let gen_natural = QCheck.map (fun i -> i land max_int) QCheck.int

let gen_chunk =
  let chars = "abcdefghijklmnopqrstuvwxyz0123456789" in
  QCheck.map
    (fun n -> String.init n (fun i -> chars.[((i * 7) + n) mod String.length chars]))
    (QCheck.int_bound 12)
;;

type io_op =
  [ `Consume of int
  | `Peek
  | `Write of string
  ]

let gen_op : io_op QCheck.arbitrary =
  QCheck.map
    (fun (kind, (s, n)) ->
       match kind with
       | 0 -> `Write s
       | 1 -> `Consume n
       | _ -> `Peek)
    (QCheck.pair (QCheck.int_bound 2) (QCheck.pair gen_chunk gen_natural))
;;

let gen_ops : io_op list QCheck.arbitrary =
  QCheck.list_size (QCheck.Gen.int_range 0 25) gen_op
;;

let%expect_test "buffer conservation and FIFO order" =
  QCheck.Test.check_exn
    (QCheck.Test.make
       ~name:"buffer conservation"
       (QCheck.pair (QCheck.map (fun i -> 16 + (i land 0x3F)) gen_natural) gen_ops)
       (fun (cap, ops) ->
          let b = Ax_io.Buffers.create cap in
          let model = Buffer.create 128 in
          let model_len = ref 0 in
          List.iter
            (fun op ->
               match op with
               | `Write s ->
                 let avail = Ax_io.Buffers.writable b in
                 let written =
                   Ax_io.Buffers.write b (Bytes.of_string s) ~off:0 ~len:(String.length s)
                 in
                 assert (written = min (String.length s) avail);
                 Buffer.add_subbytes model (Bytes.of_string s) 0 written;
                 model_len := !model_len + written
               | `Consume n ->
                 let n = min n !model_len in
                 assert (n <= Ax_io.Buffers.length b);
                 Ax_io.Buffers.consume b n;
                 (* drop n bytes from model front *)
                 let s = Buffer.contents model in
                 Buffer.clear model;
                 Buffer.add_string model (String.sub s n (String.length s - n));
                 model_len := !model_len - n
               | `Peek ->
                 let tmp = Bytes.create (max 1 !model_len) in
                 let got = Ax_io.Buffers.read b tmp ~off:0 ~len:(Bytes.length tmp) in
                 assert (got = min (Bytes.length tmp) !model_len);
                 assert (
                   Ax_io.Buffers.length b + Ax_io.Buffers.writable b
                   = Ax_io.Buffers.capacity b);
                 assert (!model_len = Ax_io.Buffers.length b))
            ops;
          (* drain and compare FIFO *)
          let tmp = Bytes.create (max 1 !model_len) in
          let got = Ax_io.Buffers.read b tmp ~off:0 ~len:(Bytes.length tmp) in
          Ax_io.Buffers.consume b got;
          assert (Bytes.sub_string tmp 0 got = String.sub (Buffer.contents model) 0 got);
          true));
  [%expect {| |}]
;;

let gen_request =
  QCheck.map
    (fun (m, p) ->
       let meth = if m land 1 = 0 then "GET" else "POST" in
       Printf.sprintf "%s %s HTTP/1.1\r\nHost: x\r\nContent-Length: 0\r\n\r\n" meth p)
    (QCheck.pair
       gen_natural
       (QCheck.map (fun i -> "/r" ^ string_of_int (i land 0xFF)) gen_natural))
;;

let count_status_lines s =
  let n = ref 0 in
  let needle = "HTTP/1.1 " in
  let ln = String.length needle in
  let rec go i =
    if i + ln > String.length s
    then !n
    else if String.sub s i ln = needle
    then (
      incr n;
      go (i + ln))
    else go (i + 1)
  in
  go 0
;;

let%expect_test "connection framing: pipelined requests never dropped" =
  QCheck.Test.check_exn
    (QCheck.Test.make
       ~name:"connection framing"
       (QCheck.list_size (QCheck.Gen.int_range 0 15) gen_request)
       (fun reqs ->
          let app = mk_app () in
          let conn = Ax_io.Connection.create app in
          let wire = String.concat "" reqs in
          Ax_io.Connection.feed
            conn
            (Bytes.of_string wire)
            ~off:0
            ~len:(String.length wire);
          let out = drain_all conn in
          let expected = List.length reqs in
          (* every generated request is either answered (200/404/405) or the
            whole stream errors once; count status lines == requests answered *)
          let answered = count_status_lines out in
          assert (answered <= expected);
          assert (answered = expected || Ax_io.Connection.error conn <> None);
          Ax_io.Connection.close conn;
          true));
  [%expect {| |}]
;;

(* ---------- stateful command-sequence models ---------- *)

let gen_chunk64 =
  QCheck.map
    (fun cs -> String.concat "" (List.map (fun c -> String.make 1 c) cs))
    (QCheck.list_size (QCheck.Gen.int_range 0 64) QCheck.char)
;;

type buf_cmd =
  [ `Clear
  | `Compact
  | `Consume of int
  | `Read_out of int
  | `Write of string
  ]

let gen_buf_cmd : buf_cmd QCheck.arbitrary =
  QCheck.map
    (fun (k, s, n) ->
       match k mod 5 with
       | 0 -> `Write s
       | 1 -> `Consume n
       | 2 -> `Read_out n
       | 3 -> `Compact
       | _ -> `Clear)
    (QCheck.triple (QCheck.int_bound 4) gen_chunk64 (QCheck.int_bound 512))
;;

let gen_buf_cmds : buf_cmd list QCheck.arbitrary =
  QCheck.list_size (QCheck.Gen.int_range 0 15) gen_buf_cmd
;;

let%expect_test "buffers stateful command model" =
  QCheck.Test.check_exn
    (QCheck.Test.make
       ~name:"buffers command model"
       ~count:100
       (QCheck.pair (QCheck.map (fun n -> 1 + (n land 0xFF)) QCheck.nat) gen_buf_cmds)
       (fun (cap, cmds) ->
          let b = Ax_io.Buffers.create cap in
          let model = Buffer.create 256 in
          let mlen = ref 0 in
          let check () =
            assert (
              Ax_io.Buffers.length b + Ax_io.Buffers.writable b = Ax_io.Buffers.capacity b);
            assert (Ax_io.Buffers.length b = !mlen)
          in
          let drop_front n =
            let s = Buffer.contents model in
            Buffer.clear model;
            Buffer.add_string model (String.sub s n (String.length s - n))
          in
          List.iter
            (fun cmd ->
               (match cmd with
                | `Write s ->
                  let avail = Ax_io.Buffers.writable b in
                  let written =
                    Ax_io.Buffers.write
                      b
                      (Bytes.of_string s)
                      ~off:0
                      ~len:(String.length s)
                  in
                  assert (written = min (String.length s) avail);
                  Buffer.add_substring model s 0 written;
                  mlen := !mlen + written
                | `Consume n ->
                  let n = min n !mlen in
                  assert (n <= Ax_io.Buffers.length b);
                  Ax_io.Buffers.consume b n;
                  drop_front n;
                  mlen := !mlen - n
                | `Read_out n ->
                  let n = min n !mlen in
                  let tmp = Bytes.create (max 1 n) in
                  let got = Ax_io.Buffers.read b tmp ~off:0 ~len:n in
                  assert (got = n);
                  Ax_io.Buffers.consume b got;
                  assert (
                    Bytes.sub_string tmp 0 got = String.sub (Buffer.contents model) 0 got);
                  drop_front got;
                  mlen := !mlen - got
                | `Compact ->
                  let before = Ax_io.Buffers.length b in
                  Ax_io.Buffers.compact b;
                  assert (Ax_io.Buffers.length b = before)
                | `Clear ->
                  Ax_io.Buffers.clear b;
                  Buffer.clear model;
                  mlen := 0);
               check ())
            cmds;
          (* final FIFO drain must equal the model exactly *)
          let tmp = Bytes.create (max 1 !mlen) in
          let got = Ax_io.Buffers.read b tmp ~off:0 ~len:(Bytes.length tmp) in
          assert (got = !mlen);
          assert (Bytes.sub_string tmp 0 got = String.sub (Buffer.contents model) 0 got);
          true));
  [%expect {||}]
;;

let req_pool =
  [| "GET /ping HTTP/1.1\r\nHost: x\r\n\r\n"
   ; "GET /users/42 HTTP/1.1\r\nHost: x\r\n\r\n"
   ; "GET /missing HTTP/1.1\r\nHost: x\r\n\r\n"
   ; "POST /ping HTTP/1.1\r\nHost: x\r\nContent-Length: 0\r\n\r\n"
  |]
;;

let bad_pool = [| "GARBAGE\r\n\r\n"; "BAD\r\n\r\n"; "!!\r\n\r\n" |]
let pick_str pool i = pool.(i mod Array.length pool)

type conn_cmd =
  [ `Close
  | `Feed_bad of string
  | `Feed_req of string
  | `Read of int
  ]

let gen_conn_cmd : conn_cmd QCheck.arbitrary =
  QCheck.map
    (fun (k, i, n) ->
       match k mod 6 with
       | 0 | 1 -> `Feed_req (pick_str req_pool i)
       | 2 -> `Feed_bad (pick_str bad_pool i)
       | 3 | 4 -> `Read n
       | _ -> `Close)
    (QCheck.triple (QCheck.int_bound 5) QCheck.nat (QCheck.int_bound 4096))
;;

let gen_conn_cmds : conn_cmd list QCheck.arbitrary =
  QCheck.list_size (QCheck.Gen.int_range 0 15) gen_conn_cmd
;;

let%expect_test "connection stateful command model" =
  QCheck.Test.check_exn
    (QCheck.Test.make
       ~name:"connection command model"
       ~count:100
       gen_conn_cmds
       (fun cmds ->
          let conn = Ax_io.Connection.create (mk_app ()) in
          let drained = Buffer.create 512 in
          let scratch = Bytes.create 4096 in
          let fed = ref [] in
          let dead = ref false in
          let status_at_close = ref None in
          let check_alive () =
            assert (Ax_io.Connection.readable conn >= 0);
            (match Ax_io.Connection.state conn with
             | Ax_io.Connection.Closed -> assert (Ax_io.Connection.readable conn = 0)
             | _ -> ());
            assert (count_status_lines (Buffer.contents drained) <= List.length !fed)
          in
          List.iter
            (fun cmd ->
               (* mirror feed acceptance: Closing/Closed connections ignore input *)
               (match Ax_io.Connection.state conn with
                | Ax_io.Connection.Closing | Ax_io.Connection.Closed -> dead := true
                | _ -> ());
               (match cmd with
                | `Feed_req s ->
                  Ax_io.Connection.feed
                    conn
                    (Bytes.of_string s)
                    ~off:0
                    ~len:(String.length s);
                  if not !dead then fed := `Ok :: !fed
                | `Feed_bad s ->
                  Ax_io.Connection.feed
                    conn
                    (Bytes.of_string s)
                    ~off:0
                    ~len:(String.length s);
                  if not !dead then fed := `Bad :: !fed
                | `Read n ->
                  let got =
                    Ax_io.Connection.read_out conn scratch ~off:0 ~len:(min n 4096)
                  in
                  Buffer.add_subbytes drained scratch 0 got
                | `Close ->
                  Ax_io.Connection.close conn;
                  if !status_at_close = None
                  then
                    status_at_close := Some (count_status_lines (Buffer.contents drained)));
               check_alive ())
            cmds;
          (* drain everything still pending; keep-alive pipelining must not
            lose a single response *)
          let out = drain_all conn in
          Buffer.add_string drained out;
          let total = count_status_lines (Buffer.contents drained) in
          (match !status_at_close with
           | Some n -> assert (total = n)
           | None ->
             (* inputs after the first Bad are dropped with the connection *)
             let rec count_until_bad acc = function
               | [] -> acc
               | `Bad :: _ -> acc + 1
               | `Ok :: rest -> count_until_bad (acc + 1) rest
             in
             assert (total = count_until_bad 0 (List.rev !fed)));
          true));
  [%expect {||}]
;;

(* ---------- worker pool: N domains + SO_REUSEPORT + poll ---------- *)

(* Counts only socket fds: the OCaml runtime lazily creates anon-inode fds
   (eventpoll/eventfd/timerfd) on first domain spawn, which would make a raw
   fd delta nondeterministic across test ordering. *)
let count_socket_fds () =
  let dir = Unix.opendir "/proc/self/fd" in
  let n = ref 0 in
  (try
     while true do
       let name = Unix.readdir dir in
       if name <> "." && name <> ".."
       then (
         let target =
           try Unix.readlink ("/proc/self/fd/" ^ name) with
           | _ -> ""
         in
         if String.starts_with ~prefix:"socket:" target then incr n)
     done
   with
   | End_of_file -> ());
  Unix.closedir dir;
  !n
;;

let find_sub s sub =
  let n = String.length s
  and m = String.length sub in
  let rec go i =
    if i + m > n then -1 else if String.sub s i m = sub then i else go (i + 1)
  in
  go 0
;;

let read_response fd =
  let acc = Buffer.create 512 in
  let tmp = Bytes.create 4096 in
  let rec loop () =
    let s = Buffer.contents acc in
    let he = find_sub s "\r\n\r\n" in
    if he >= 0
    then (
      let headers = String.sub s 0 he in
      let cl = ref 0 in
      String.iteri
        (fun i c ->
           if
             i + 15 <= String.length headers
             && String.sub headers i 15 = "content-length:"
           then (
             let vstart = i + 15 in
             let vend =
               match String.index_from_opt headers vstart '\n' with
               | Some j -> j
               | None -> String.length headers
             in
             cl := int_of_string (String.trim (String.sub headers vstart (vend - vstart)))))
        headers;
      let want = he + 4 + !cl in
      if Buffer.length acc >= want
      then s
      else (
        let n = Unix.read fd tmp 0 4096 in
        if n <= 0
        then s
        else (
          Buffer.add_subbytes acc tmp 0 n;
          loop ())))
    else (
      let n = Unix.read fd tmp 0 4096 in
      if n <= 0
      then s
      else (
        Buffer.add_subbytes acc tmp 0 n;
        loop ()))
  in
  loop ()
;;

let client_run port =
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
        Unix.sleepf 0.02;
        connect (retry - 1))
  in
  match connect 250 with
  | None -> 0
  | Some fd ->
    let req = "GET /ping HTTP/1.1\r\nHost: localhost\r\n\r\n" in
    let ok = ref 0 in
    for _ = 1 to 3 do
      ignore (Unix.write_substring fd req 0 (String.length req));
      let resp = read_response fd in
      if String.length resp > 12 && String.sub resp 0 12 = "HTTP/1.1 200" then incr ok
    done;
    Unix.close fd;
    !ok
;;

let%expect_test "worker pool: 4 domains, 20 concurrent keep-alive clients" =
  let app = mk_app () in
  let port =
    match Ax_io.Listener.create ~host:"127.0.0.1" ~port:0 with
    | Ok l ->
      let p = Ax_io.Listener.port l in
      Ax_io.Listener.close l;
      p
    | Error _ -> failwith "listener probe failed"
  in
  let stop = Atomic.make false in
  let cfg = { Ax_io.Server.default with host = "127.0.0.1"; port; workers = 4 } in
  let fds_before = count_socket_fds () in
  let server =
    Thread.create
      (fun () ->
         ignore (Ax_io.Server.serve ~shutdown:(fun () -> Atomic.get stop) cfg app))
      ()
  in
  let oks = Array.make 20 0 in
  let results =
    Array.init 20 (fun i -> Thread.create (fun () -> oks.(i) <- client_run port) ())
  in
  Array.iter Thread.join results;
  Atomic.set stop true;
  Thread.join server;
  (* Worker-domain sockets are released via GC finalisers after domain
     teardown; a full GC makes the fd delta deterministic. *)
  Gc.full_major ();
  let fds_after = count_socket_fds () in
  Printf.printf
    "clients_ok=%d/60 socket_fd_delta=%d\n"
    (Array.fold_left ( + ) 0 oks)
    (fds_after - fds_before);
  assert (Array.for_all (( = ) 3) oks);
  assert (fds_after = fds_before);
  [%expect {| clients_ok=60/60 socket_fd_delta=0 |}]
;;

(* ---------- multi-worker shutdown race stress ---------- *)

(* Bounds a stress client socket so a wedged worker fails in <3s with
   [Unix_error] instead of hanging the suite inside [Unix.read]. *)
let stress_client port req =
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
        Unix.sleepf 0.005;
        connect (retry - 1))
  in
  match connect 600 with
  | None -> ()
  | Some fd ->
    (try
       Unix.setsockopt_float fd Unix.SO_RCVTIMEO 3.0;
       Unix.setsockopt_float fd Unix.SO_SNDTIMEO 3.0;
       let reqb = Bytes.of_string req in
       ignore (Unix.write fd reqb 0 (Bytes.length reqb));
       ignore (read_response fd);
       Unix.close fd
     with
     | _ ->
       (try Unix.close fd with
        | _ -> ()))
;;

(* 25 rapid start -> concurrent requests -> shutdown cycles against a
   4-worker SO_REUSEPORT server. Odd cycles shut down while clients are
   still in flight (drain path); even cycles shut down after clients
   finish. Every cycle must return [Ok] from [serve] — a missed
   poller wakeup or lost drain shows up as a hang or an error here. *)
let%expect_test "multi-worker SO_REUSEPORT rapid shutdown stress (25 cycles)" =
  let app = mk_app () in
  let req = "GET /ping HTTP/1.1\r\nHost: localhost\r\n\r\n" in
  let failures = ref 0 in
  for cycle = 1 to 25 do
    let port =
      match Ax_io.Listener.create ~host:"127.0.0.1" ~port:0 with
      | Ok l ->
        let p = Ax_io.Listener.port l in
        Ax_io.Listener.close l;
        p
      | Error _ -> failwith "listener probe failed"
    in
    let stop = Atomic.make false in
    let cfg =
      { Ax_io.Server.default with
        host = "127.0.0.1"
      ; port
      ; workers = 4
      ; shutdown_grace_ms = 200
      }
    in
    let result = ref None in
    let server =
      Thread.create
        (fun () ->
           result
           := Some (Ax_io.Server.serve ~shutdown:(fun () -> Atomic.get stop) cfg app))
        ()
    in
    let clients =
      Array.init 8 (fun _ -> Thread.create (fun () -> stress_client port req) ())
    in
    if cycle land 1 = 1 then Atomic.set stop true;
    Array.iter Thread.join clients;
    Atomic.set stop true;
    Thread.join server;
    match !result with
    | Some (Ok ()) -> ()
    | _ -> incr failures
  done;
  Printf.printf "cycles=25 failures=%d\n" !failures;
  assert (!failures = 0);
  [%expect {| cycles=25 failures=0 |}]
;;

(* ---------- zero-allocation hot path (OxCaml) ---------- *)

(* [Gc.allocated_bytes] is monotonic and counts minor+major allocations,
   so a minor GC firing mid-measurement cannot corrupt the delta the way
   [Gc.stat] [minor_words] promotion adjustments can. The null bracket
   cancels the boxed-float returns' own allocation. *)
let alloc_delta f =
  let a = Gc.allocated_bytes () in
  f ();
  let b = Gc.allocated_bytes () in
  let c = Gc.allocated_bytes () in
  let d = Gc.allocated_bytes () in
  let bytes_per_word = Float.of_int (Sys.word_size / 8) in
  int_of_float ((b -. a -. (d -. c)) /. bytes_per_word)
;;

let%expect_test "zero-alloc hot path" =
  let payload = "GET /ping HTTP/1.1\r\nHost: x\r\n\r\n" in
  let pbytes = Bytes.of_string payload in
  let plen = Bytes.length pbytes in
  let b = Ax_io.Buffers.create 256 in
  (* warmup *)
  ignore (Ax_io.Buffers.write b pbytes ~off:0 ~len:plen);
  Ax_io.Buffers.consume b (Ax_io.Buffers.length b);
  Ax_io.Buffers.clear b;
  let write_words =
    alloc_delta (fun () -> assert (Ax_io.Buffers.write b pbytes ~off:0 ~len:plen = plen))
  in
  let tmp = Bytes.create plen in
  let read_words =
    alloc_delta (fun () -> assert (Ax_io.Buffers.read b tmp ~off:0 ~len:plen = plen))
  in
  let consume_words = alloc_delta (fun () -> Ax_io.Buffers.consume b plen) in
  Printf.printf
    "buffers.write=%d buffers.read=%d buffers.consume=%d\n"
    write_words
    read_words
    consume_words;
  assert (write_words = 0 && read_words = 0 && consume_words = 0);
  let conn = Ax_io.Connection.create (mk_app ()) in
  (* warmup cycle: first request pays parser/serializer/Date-cache
     one-time costs; the measured feed below is steady-state. *)
  Ax_io.Connection.feed conn pbytes ~off:0 ~len:plen;
  let warm = Bytes.create 4096 in
  ignore (Ax_io.Connection.read_out conn warm ~off:0 ~len:4096);
  let feed_words =
    alloc_delta (fun () -> Ax_io.Connection.feed conn pbytes ~off:0 ~len:plen)
  in
  let scratch = Bytes.create 4096 in
  let out_words =
    alloc_delta (fun () ->
      ignore (Ax_io.Connection.read_out conn scratch ~off:0 ~len:4096))
  in
  Printf.printf "connection.feed=%d connection.read_out=%d\n" feed_words out_words;
  Ax_io.Connection.close conn;
  [%expect
    {|
    buffers.write=0 buffers.read=0 buffers.consume=0
    connection.feed=136 connection.read_out=0
    |}]
;;

(* ---------- streaming bodies ---------- *)

let stream_app chunks =
  let app = mk_app () in
  let q = Queue.create () in
  List.iter (fun s -> Queue.add s q) chunks;
  App.get
    "/stream"
    (fun _ ->
       Response.stream ~content_type:"text/plain" (fun () ->
         if Queue.is_empty q then None else Some (Queue.pop q)))
    app
;;

let count_sub s sub =
  let n = String.length sub
  and m = String.length s in
  let rec go i acc =
    if i + n > m
    then acc
    else if String.sub s i n = sub
    then go (i + 1) (acc + 1)
    else go (i + 1) acc
  in
  go 0 0
;;

let%expect_test "connection streams chunked body then keep-alive" =
  let conn = Ax_io.Connection.create (stream_app [ "chunk-A"; "chunk-B"; "chunk-C" ]) in
  let r1 = "GET /stream HTTP/1.1\r\nHost: x\r\n\r\n" in
  Ax_io.Connection.feed conn (Bytes.of_string r1) ~off:0 ~len:(String.length r1);
  let out1 = drain_all conn in
  Printf.printf
    "stream: len=%d te=%b final=%b chunks=%d state=%s\n"
    (String.length out1)
    (find_sub out1 "transfer-encoding: chunked" >= 0)
    (find_sub out1 "0\r\n\r\n" >= 0)
    (count_sub out1 "chunk-")
    (match Ax_io.Connection.state conn with
     | Ax_io.Connection.Keep_alive -> "Keep_alive"
     | Ax_io.Connection.Streaming -> "Streaming"
     | Ax_io.Connection.Reading_head -> "Reading_head"
     | _ -> "other");
  let r2 = "GET /ping HTTP/1.1\r\nHost: x\r\n\r\n" in
  Ax_io.Connection.feed conn (Bytes.of_string r2) ~off:0 ~len:(String.length r2);
  let out2 = drain_all conn in
  Printf.printf
    "after: head=%S state=%s\n"
    (String.sub out2 0 15)
    (match Ax_io.Connection.state conn with
     | Ax_io.Connection.Keep_alive -> "Keep_alive"
     | _ -> "other");
  Ax_io.Connection.close conn;
  [%expect
    {|
    stream: len=114 te=true final=true chunks=3 state=Reading_head
    after: head="HTTP/1.1 200 OK" state=other
    |}]
;;

let%expect_test "connection drains 512KiB stream incrementally without overflow" =
  let chunks =
    List.init 8 (fun i -> Printf.sprintf "chunk-%d-" i ^ String.make 65536 'a')
  in
  let conn = Ax_io.Connection.create (stream_app chunks) in
  let r1 = "GET /stream HTTP/1.1\r\nHost: x\r\n\r\n" in
  Ax_io.Connection.feed conn (Bytes.of_string r1) ~off:0 ~len:(String.length r1);
  let out = drain_all conn in
  let tail = String.sub out (String.length out - 5) 5 in
  Printf.printf
    "big: len=%d chunks=%d final=%b tail=%S state=%s\n"
    (String.length out)
    (count_sub out "chunk-")
    (tail = "0\r\n\r\n")
    tail
    (match Ax_io.Connection.state conn with
     | Ax_io.Connection.Keep_alive -> "Keep_alive"
     | Ax_io.Connection.Reading_head -> "Reading_head"
     | _ -> "other");
  Ax_io.Connection.close conn;
  [%expect {| big: len=524598 chunks=8 final=true tail="0\r\n\r\n" state=Reading_head |}]
;;

let%expect_test "stream generator exception truncates without final chunk" =
  let fail_app =
    App.create ()
    |> App.get "/boom-stream" (fun _ ->
      let state = ref 0 in
      Response.stream ~content_type:"text/plain" (fun () ->
        incr state;
        if !state = 1 then Some "partial-data" else raise (Failure "stream boom")))
  in
  let conn = Ax_io.Connection.create fail_app in
  let r1 = "GET /boom-stream HTTP/1.1\r\nHost: x\r\n\r\n" in
  Ax_io.Connection.feed conn (Bytes.of_string r1) ~off:0 ~len:(String.length r1);
  let out = drain_all conn in
  let has_final = find_sub out "0\r\n\r\n" >= 0 in
  Printf.printf
    "exc: len=%d has_partial=%b has_final=%b state=%s err=%s\n"
    (String.length out)
    (find_sub out "partial-data" >= 0)
    has_final
    (match Ax_io.Connection.state conn with
     | Ax_io.Connection.Closing -> "Closing"
     | Ax_io.Connection.Closed -> "Closed"
     | _ -> "other")
    (match Ax_io.Connection.error conn with
     | Some e -> Ax_types.Error.kind e
     | None -> "none");
  Ax_io.Connection.close conn;
  [%expect {| exc: len=90 has_partial=true has_final=false state=Closed err=internal |}]
;;

(* ---------- shared per-worker write slab ---------- *)

(* Removes the cached "Date:" header line so two connections' outputs can
   be compared byte-for-byte regardless of the second boundary. *)
let drop_date_lines s =
  String.concat
    "\n"
    (List.filter
       (fun l ->
          let n = String.length l in
          not (n >= 5 && String.lowercase_ascii (String.sub l 0 5) = "date:"))
       (String.split_on_char '\n' s))
;;

let%expect_test "write slab: pipelined keep-alive responses share the slab" =
  let slab = Bytes.create 4096 in
  let conn = Ax_io.Connection.create ~write_slab:slab (mk_app ()) in
  let r1 = "GET /ping HTTP/1.1\r\nHost: x\r\n\r\n" in
  let r2 = "GET /users/7 HTTP/1.1\r\nHost: x\r\n\r\n" in
  let both = r1 ^ r2 in
  Ax_io.Connection.feed conn (Bytes.of_string both) ~off:0 ~len:(String.length both);
  let out = drain_all conn in
  (* Sequential reuse: [slab_pos] must reset once the ring drains, so a
     later request packs at offset 0 again. *)
  Ax_io.Connection.feed conn (Bytes.of_string r1) ~off:0 ~len:(String.length r1);
  let out2 = drain_all conn in
  Printf.printf
    "pipelined_200=%d pong=%b user7=%b reuse_pong=%b\n"
    (count_sub out "HTTP/1.1 200 OK")
    (find_sub out "pong" >= 0)
    (find_sub out "user=7" >= 0)
    (find_sub out2 "pong" >= 0);
  [%expect {| pipelined_200=2 pong=true user7=true reuse_pong=true |}]
;;

let%expect_test "connection.feed allocation with write slab" =
  let payload = "GET /ping HTTP/1.1\r\nHost: x\r\n\r\n" in
  let pbytes = Bytes.of_string payload in
  let plen = Bytes.length pbytes in
  let slab = Bytes.create 32768 in
  let conn = Ax_io.Connection.create ~write_slab:slab (mk_app ()) in
  (* warmup cycle pays parser/serializer/Date-cache one-time costs *)
  Ax_io.Connection.feed conn pbytes ~off:0 ~len:plen;
  let warm = Bytes.create 4096 in
  ignore (Ax_io.Connection.read_out conn warm ~off:0 ~len:4096);
  let feed_words =
    alloc_delta (fun () -> Ax_io.Connection.feed conn pbytes ~off:0 ~len:plen)
  in
  let scratch = Bytes.create 4096 in
  let out_words =
    alloc_delta (fun () ->
      ignore (Ax_io.Connection.read_out conn scratch ~off:0 ~len:4096))
  in
  Printf.printf "slab feed=%d read_out=%d\n" feed_words out_words;
  [%expect {| slab feed=127 read_out=0 |}]
;;

let%expect_test "write slab: oversized response falls back to serialize" =
  (* 48-byte slab is smaller than any wire response: every dispatch takes
     the fresh [serialize] path without touching slab bytes. *)
  let slab = Bytes.create 48 in
  let conn = Ax_io.Connection.create ~write_slab:slab (mk_app ()) in
  let r = "GET /ping HTTP/1.1\r\nHost: x\r\n\r\n" in
  Ax_io.Connection.feed conn (Bytes.of_string r) ~off:0 ~len:(String.length r);
  let out = drain_all conn in
  Printf.printf
    "status200=%b pong=%b\n"
    (find_sub out "200 OK" >= 0)
    (find_sub out "pong" >= 0);
  [%expect {| status200=true pong=true |}]
;;

let%expect_test "write slab: pipelined tail overflow falls back cleanly" =
  (* 160-byte slab fits the first ~79-byte response but not two: the
     second dispatch must take [serialize] without corrupting the first
     response's slab bytes already queued. *)
  let slab = Bytes.create 160 in
  let conn = Ax_io.Connection.create ~write_slab:slab (mk_app ()) in
  let r1 = "GET /ping HTTP/1.1\r\nHost: x\r\n\r\n" in
  let r2 = "GET /users/7 HTTP/1.1\r\nHost: x\r\n\r\n" in
  let both = r1 ^ r2 in
  Ax_io.Connection.feed conn (Bytes.of_string both) ~off:0 ~len:(String.length both);
  let out = drain_all conn in
  Printf.printf
    "status200=%d pong=%b user7=%b\n"
    (count_sub out "HTTP/1.1 200 OK")
    (find_sub out "pong" >= 0)
    (find_sub out "user=7" >= 0);
  [%expect {| status200=2 pong=true user7=true |}]
;;

let%expect_test "write slab: partial drain privatizes before next connection" =
  let slab = Bytes.create 4096 in
  let app = mk_app () in
  let connA = Ax_io.Connection.create ~write_slab:slab app in
  let connB = Ax_io.Connection.create ~write_slab:slab app in
  let rA = "GET /users/42 HTTP/1.1\r\nHost: x\r\n\r\n" in
  let rB = "GET /ping HTTP/1.1\r\nHost: x\r\n\r\n" in
  (* Reference bytes from a slab-less connection. *)
  let ref_conn = Ax_io.Connection.create app in
  Ax_io.Connection.feed ref_conn (Bytes.of_string rA) ~off:0 ~len:(String.length rA);
  let expected = drop_date_lines (drain_all ref_conn) in
  Ax_io.Connection.close ref_conn;
  (* connA feeds, then drains in 37-byte chunks — each partial [read_out]
     must privatize the unsent slab tail before connB reuses the slab. *)
  Ax_io.Connection.feed connA (Bytes.of_string rA) ~off:0 ~len:(String.length rA);
  let scratch = Bytes.create 37 in
  let acc = Buffer.create 256 in
  let interleaved = ref false in
  while Ax_io.Connection.readable connA > 0 do
    let n = Ax_io.Connection.read_out connA scratch ~off:0 ~len:37 in
    Buffer.add_subbytes acc scratch 0 n;
    if (not !interleaved) && Ax_io.Connection.readable connA > 0
    then (
      interleaved := true;
      Ax_io.Connection.feed connB (Bytes.of_string rB) ~off:0 ~len:(String.length rB);
      let b_out = drain_all connB in
      if find_sub b_out "pong" < 0 then failwith "connB output corrupted")
  done;
  let got = drop_date_lines (Buffer.contents acc) in
  Printf.printf "interleaved=%b match=%b\n" !interleaved (String.equal got expected);
  Ax_io.Connection.close connA;
  Ax_io.Connection.close connB;
  [%expect {| interleaved=true match=true |}]
;;

let%expect_test "write slab: streaming body bypasses slab safely" =
  let slab = Bytes.create 4096 in
  let conn = Ax_io.Connection.create ~write_slab:slab (stream_app [ "s-A"; "s-B" ]) in
  let r = "GET /stream HTTP/1.1\r\nHost: x\r\n\r\n" in
  Ax_io.Connection.feed conn (Bytes.of_string r) ~off:0 ~len:(String.length r);
  let out = drain_all conn in
  Printf.printf
    "chunked=%b sA=%b sB=%b final=%b\n"
    (find_sub out "chunked" >= 0)
    (find_sub out "s-A" >= 0)
    (find_sub out "s-B" >= 0)
    (find_sub out "0\r\n\r\n" >= 0);
  Ax_io.Connection.close conn;
  [%expect {| chunked=true sA=true sB=true final=true |}]
;;

(* ---------- e2e: real TCP server streaming SSE ---------- *)

let%expect_test "e2e server streams three SSE events over TCP" =
  let app =
    App.create ()
    |> App.get "/events" (fun _ ->
      Response.sse
        (List.to_seq
           [ Sse.event ~event:"tick" ~id:"1" "one"
           ; Sse.event "two"
           ; Sse.event ~id:"3" "three"
           ]))
  in
  let port =
    match Ax_io.Listener.create ~host:"127.0.0.1" ~port:0 with
    | Ok l ->
      let p = Ax_io.Listener.port l in
      Ax_io.Listener.close l;
      p
    | Error _ -> failwith "listener probe failed"
  in
  let stop = Atomic.make false in
  let cfg = { Ax_io.Server.default with host = "127.0.0.1"; port; workers = 1 } in
  let server =
    Thread.create
      (fun () ->
         ignore (Ax_io.Server.serve ~shutdown:(fun () -> Atomic.get stop) cfg app))
      ()
  in
  Unix.sleepf 0.1;
  let fd = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.connect fd (Unix.ADDR_INET (Unix.inet_addr_of_string "127.0.0.1", port));
  let req = "GET /events HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n" in
  ignore (Unix.write_substring fd req 0 (String.length req));
  let buf = Bytes.create 4096 in
  let acc = Buffer.create 1024 in
  let rec read_all () =
    match Unix.read fd buf 0 4096 with
    | 0 -> ()
    | n ->
      Buffer.add_subbytes acc buf 0 n;
      read_all ()
    | exception _ -> ()
  in
  read_all ();
  Unix.close fd;
  Atomic.set stop true;
  Thread.join server;
  let out = Buffer.contents acc in
  Printf.printf
    "e2e: len=%d e1=%b e2=%b e3=%b final=%b\n"
    (String.length out)
    (find_sub out "data: one" >= 0)
    (find_sub out "data: two" >= 0)
    (find_sub out "data: three" >= 0)
    (find_sub out "0\r\n\r\n" >= 0);
  [%expect {| e2e: len=224 e1=true e2=true e3=true final=true |}]
;;

(* ---------- QCheck: chunked reassembly oracle ---------- *)

let gen_stream_chunk =
  QCheck.map
    (fun n ->
       let len = n mod 70000 in
       String.init len (fun i -> Char.chr (32 + ((i + n) mod 95))))
    (QCheck.int_range 0 70000)
;;

let gen_stream_chunks = QCheck.list_size (QCheck.Gen.int_range 1 12) gen_stream_chunk

let find_sub_from s sub from =
  let n = String.length sub
  and m = String.length s in
  let rec go i =
    if i + n > m then -1 else if String.sub s i n = sub then i else go (i + 1)
  in
  go from
;;

(* Parses the body of an HTTP/1.1 chunked response back into payload bytes. *)
let reassemble_chunked wire =
  let h_end = find_sub wire "\r\n\r\n" in
  assert (h_end >= 0);
  let pos = ref (h_end + 4) in
  let acc = Buffer.create 1024 in
  let rec loop () =
    let line_end = find_sub_from wire "\r\n" !pos in
    assert (line_end >= 0);
    let size_str = String.sub wire !pos (line_end - !pos) in
    let size = int_of_string ("0x" ^ size_str) in
    pos := line_end + 2;
    if size = 0
    then ()
    else (
      Buffer.add_substring acc wire !pos size;
      pos := !pos + size + 2;
      loop ())
  in
  loop ();
  Buffer.contents acc
;;

let check_chunked_roundtrip chunks =
  let q = Queue.create () in
  List.iter (fun s -> Queue.add s q) chunks;
  let app =
    App.create ()
    |> App.get "/s" (fun _ ->
      Response.stream ~content_type:"application/octet-stream" (fun () ->
        if Queue.is_empty q then None else Some (Queue.pop q)))
  in
  let conn = Ax_io.Connection.create app in
  let req = "GET /s HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n" in
  Ax_io.Connection.feed conn (Bytes.of_string req) ~off:0 ~len:(String.length req);
  let out = drain_all conn in
  Ax_io.Connection.close conn;
  let expected = String.concat "" (List.filter (fun s -> s <> "") chunks) in
  let actual = reassemble_chunked out in
  actual = expected
;;

let%expect_test "chunked stream reassembly oracle" =
  QCheck.Test.check_exn
    (QCheck.Test.make
       ~name:"chunked reassembly"
       ~count:100
       gen_stream_chunks
       check_chunked_roundtrip);
  [%expect {||}]
;;

(* ---------- E7: production limits, timeouts, graceful shutdown ---------- *)

let read_all_fd fd =
  let buf = Bytes.create 65536 in
  let acc = Buffer.create 4096 in
  let rec loop () =
    match Unix.read fd buf 0 (Bytes.length buf) with
    | 0 -> ()
    | n ->
      Buffer.add_subbytes acc buf 0 n;
      loop ()
    | exception _ -> ()
  in
  loop ();
  Buffer.contents acc
;;

let probe_port () =
  match Ax_io.Listener.create ~host:"127.0.0.1" ~port:0 with
  | Ok l ->
    let p = Ax_io.Listener.port l in
    Ax_io.Listener.close l;
    p
  | Error _ -> failwith "listener probe failed"
;;

let tcp_connect port =
  let fd = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.connect fd (Unix.ADDR_INET (Unix.inet_addr_of_string "127.0.0.1", port));
  fd
;;

let%expect_test "payload limit: oversize body -> 413, server survives" =
  let app =
    App.create ()
    |> App.post "/echo" (fun _ -> Response.text "ok")
    |> App.get "/ping" (fun _ -> Response.text "pong")
  in
  let port = probe_port () in
  let stop = Atomic.make false in
  let cfg =
    { Ax_io.Server.default with
      host = "127.0.0.1"
    ; port
    ; workers = 1
    ; max_body_bytes = 64
    }
  in
  let server =
    Thread.create
      (fun () ->
         ignore (Ax_io.Server.serve ~shutdown:(fun () -> Atomic.get stop) cfg app))
      ()
  in
  Unix.sleepf 0.1;
  let fd1 = tcp_connect port in
  let big = String.make 100 'a' in
  let req1 = "POST /echo HTTP/1.1\r\nHost: x\r\nContent-Length: 100\r\n\r\n" ^ big in
  ignore (Unix.write_substring fd1 req1 0 (String.length req1));
  let r1 = read_all_fd fd1 in
  Unix.close fd1;
  let fd2 = tcp_connect port in
  let req2 = "GET /ping HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n" in
  ignore (Unix.write_substring fd2 req2 0 (String.length req2));
  let r2 = read_all_fd fd2 in
  Unix.close fd2;
  Atomic.set stop true;
  Thread.join server;
  let over = find_sub r1 "413" >= 0 in
  let ok = find_sub r2 "200" >= 0 in
  Printf.printf "oversize_413=%b followup_200=%b\n" over ok;
  assert over;
  assert ok;
  [%expect {| oversize_413=true followup_200=true |}]
;;

let%expect_test "header limit: oversized head -> 400, server survives" =
  let app = App.create () |> App.get "/ping" (fun _ -> Response.text "pong") in
  let port = probe_port () in
  let stop = Atomic.make false in
  let cfg =
    { Ax_io.Server.default with
      host = "127.0.0.1"
    ; port
    ; workers = 1
    ; max_header_bytes = 128
    }
  in
  let server =
    Thread.create
      (fun () ->
         ignore (Ax_io.Server.serve ~shutdown:(fun () -> Atomic.get stop) cfg app))
      ()
  in
  Unix.sleepf 0.1;
  let fd1 = tcp_connect port in
  let pad = String.make 400 'x' in
  let req1 = "GET /ping HTTP/1.1\r\nHost: x\r\nX-Pad: " ^ pad ^ "\r\n\r\n" in
  ignore (Unix.write_substring fd1 req1 0 (String.length req1));
  let r1 = read_all_fd fd1 in
  Unix.close fd1;
  let fd2 = tcp_connect port in
  let req2 = "GET /ping HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n" in
  ignore (Unix.write_substring fd2 req2 0 (String.length req2));
  let r2 = read_all_fd fd2 in
  Unix.close fd2;
  Atomic.set stop true;
  Thread.join server;
  let rejected = find_sub r1 "400" >= 0 in
  let ok = find_sub r2 "200" >= 0 in
  Printf.printf "oversize_head_400=%b followup_200=%b\n" rejected ok;
  assert rejected;
  assert ok;
  [%expect {| oversize_head_400=true followup_200=true |}]
;;

let%expect_test "read_timeout evicts stalled client, healthy client unaffected" =
  let app = App.create () |> App.get "/ping" (fun _ -> Response.text "pong") in
  let port = probe_port () in
  let stop = Atomic.make false in
  let cfg =
    { Ax_io.Server.default with
      host = "127.0.0.1"
    ; port
    ; workers = 1
    ; read_timeout_ms = 60
    ; write_timeout_ms = 2000
    }
  in
  let server =
    Thread.create
      (fun () ->
         ignore (Ax_io.Server.serve ~shutdown:(fun () -> Atomic.get stop) cfg app))
      ()
  in
  Unix.sleepf 0.1;
  (* stalled client: partial head, then silence *)
  let stalled = tcp_connect port in
  let partial = "GET /ping HTTP/1.1\r\nHost: x" in
  ignore (Unix.write_substring stalled partial 0 (String.length partial));
  (* healthy client on a second connection *)
  let healthy = tcp_connect port in
  let req = "GET /ping HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n" in
  ignore (Unix.write_substring healthy req 0 (String.length req));
  let r = read_response healthy in
  Unix.close healthy;
  (* the stalled conn must be closed by the server: select says readable,
     read returns 0 (EOF) *)
  let ev = Unix.select [ stalled ] [] [] 2.0 in
  let closed =
    match ev with
    | [], _, _ -> false
    | _, _, _ ->
      (match Unix.read stalled (Bytes.create 16) 0 16 with
       | 0 -> true
       | _ -> false
       | exception _ -> true)
  in
  Unix.close stalled;
  Atomic.set stop true;
  Thread.join server;
  let ok = find_sub r "200" >= 0 in
  Printf.printf "stalled_closed=%b healthy_200=%b\n" closed ok;
  assert closed;
  assert ok;
  [%expect {| stalled_closed=true healthy_200=true |}]
;;

let%expect_test "graceful shutdown drains in-flight request" =
  let entered = Atomic.make false in
  let release = Atomic.make false in
  let app =
    App.create ()
    |> App.get "/slow" (fun _ ->
      Atomic.set entered true;
      while not (Atomic.get release) do
        Unix.sleepf 0.005
      done;
      Response.text "slow-done")
    |> App.get "/ping" (fun _ -> Response.text "pong")
  in
  let port = probe_port () in
  let stop = Atomic.make false in
  let cfg =
    { Ax_io.Server.default with
      host = "127.0.0.1"
    ; port
    ; workers = 1
    ; shutdown_grace_ms = 5000
    }
  in
  let server =
    Thread.create
      (fun () ->
         ignore (Ax_io.Server.serve ~shutdown:(fun () -> Atomic.get stop) cfg app))
      ()
  in
  Unix.sleepf 0.1;
  let slow = tcp_connect port in
  let req = "GET /slow HTTP/1.1\r\nHost: x\r\n\r\n" in
  ignore (Unix.write_substring slow req 0 (String.length req));
  (* wait until the handler is inside the critical section *)
  let rec wait_entered n =
    if Atomic.get entered || n <= 0
    then Atomic.get entered
    else (
      Unix.sleepf 0.01;
      wait_entered (n - 1))
  in
  assert (wait_entered 500);
  Atomic.set stop true;
  (* a new connection is not serviced while the in-flight request holds *)
  let probe = tcp_connect port in
  let preq = "GET /ping HTTP/1.1\r\nHost: x\r\n\r\n" in
  ignore (Unix.write_substring probe preq 0 (String.length preq));
  let ev = Unix.select [ probe ] [] [] 0.3 in
  let probe_serviced =
    match ev with
    | [], _, _ -> false
    | _, _, _ -> true
  in
  Atomic.set release true;
  let r1 = read_all_fd slow in
  Unix.close slow;
  Unix.close probe;
  Thread.join server;
  (* after shutdown the listener is gone: connect must fail *)
  let refused =
    try
      let fd = tcp_connect port in
      Unix.close fd;
      false
    with
    | _ -> true
  in
  let ok = find_sub r1 "200" >= 0 && find_sub r1 "slow-done" >= 0 in
  Printf.printf
    "inflight_200=%b probe_unserviced=%b refused=%b\n"
    ok
    (not probe_serviced)
    refused;
  assert ok;
  assert (not probe_serviced);
  assert refused;
  [%expect {| inflight_200=true probe_unserviced=true refused=true |}]
;;

(* ---------- E7 QCheck: body limit boundary ---------- *)

let check_body_limit limit len =
  let app = App.create () |> App.post "/echo" (fun _ -> Response.text "ok") in
  let lim = { Ax_http1.Limits.default with max_body_bytes = limit } in
  let conn = Ax_io.Connection.create ~limits:lim app in
  let head =
    Printf.sprintf "POST /echo HTTP/1.1\r\nHost: x\r\nContent-Length: %d\r\n\r\n" len
  in
  let hb = Bytes.of_string head in
  let bb = Bytes.make len 'a' in
  let req = Bytes.cat hb bb in
  Ax_io.Connection.feed conn req ~off:0 ~len:(Bytes.length req);
  let buf = Bytes.create 65536 in
  let acc = Buffer.create 256 in
  let rec drain () =
    if Ax_io.Connection.readable conn > 0
    then (
      let n = Ax_io.Connection.read_out conn buf ~off:0 ~len:(Bytes.length buf) in
      Buffer.add_subbytes acc buf 0 n;
      drain ())
  in
  drain ();
  Ax_io.Connection.close conn;
  let out = Buffer.contents acc in
  let want = if len <= limit then "HTTP/1.1 200" else "HTTP/1.1 413" in
  String.length out >= String.length want && String.sub out 0 (String.length want) = want
;;

let%expect_test "body limit boundary property" =
  QCheck.Test.check_exn
    (QCheck.Test.make
       ~name:"body limit boundary"
       ~count:150
       (QCheck.pair (QCheck.int_range 16 256) (QCheck.int_range 0 512))
       (fun (limit, len) -> check_body_limit limit len));
  [%expect {||}]
;;

(* ---------- E7b: graceful-shutdown liveness ---------- *)

let%expect_test "stuck handler forcibly closed at grace deadline, bounded return" =
  let entered = Atomic.make false in
  let release = Atomic.make false in
  let app =
    App.create ()
    |> App.get "/stuck" (fun _ ->
      Atomic.set entered true;
      while not (Atomic.get release) do
        Unix.sleepf 0.005
      done;
      Response.text "never")
  in
  let port = probe_port () in
  let stop = Atomic.make false in
  let cfg =
    { Ax_io.Server.default with
      host = "127.0.0.1"
    ; port
    ; workers = 1
    ; shutdown_grace_ms = 50
    }
  in
  let server =
    Thread.create
      (fun () ->
         ignore (Ax_io.Server.serve ~shutdown:(fun () -> Atomic.get stop) cfg app))
      ()
  in
  Unix.sleepf 0.1;
  let fd = tcp_connect port in
  let req = "GET /stuck HTTP/1.1\r\nHost: x\r\n\r\n" in
  ignore (Unix.write_substring fd req 0 (String.length req));
  let rec wait_entered n =
    if Atomic.get entered || n <= 0
    then Atomic.get entered
    else (
      Unix.sleepf 0.01;
      wait_entered (n - 1))
  in
  assert (wait_entered 500);
  let t0 = Unix.gettimeofday () in
  Atomic.set stop true;
  (* handler stays blocked well past the 50 ms grace deadline *)
  Unix.sleepf 0.15;
  Atomic.set release true;
  Thread.join server;
  let elapsed = Unix.gettimeofday () -. t0 in
  (* the connection is closed at the drain deadline, but the completed
     response is flushed first: the client sees the 200 body then EOF *)
  let r = read_all_fd fd in
  Unix.close fd;
  let ok = find_sub r "200" >= 0 && find_sub r "never" >= 0 in
  Printf.printf "bounded_return=%b response_delivered=%b\n" (elapsed < 1.0) ok;
  assert (elapsed < 1.0);
  assert ok;
  [%expect {| bounded_return=true response_delivered=true |}]
;;

(* ---------- E7b: shared-server strong/weak properties + conn model ---------- *)

type sock_reader =
  { fd : Unix.file_descr
  ; buf : bytes
  ; mutable pos : int
  ; mutable len : int
  }

let sock_reader fd = { fd; buf = Bytes.create 8192; pos = 0; len = 0 }

let sr_fill r =
  if r.pos >= r.len
  then (
    r.len <- Unix.read r.fd r.buf 0 (Bytes.length r.buf);
    r.pos <- 0);
  r.len - r.pos
;;

let sr_take r n =
  let out = Bytes.create n in
  let rec go off =
    if off >= n
    then Bytes.unsafe_to_string out
    else if sr_fill r = 0
    then raise End_of_file
    else (
      let k = min (n - off) (r.len - r.pos) in
      Bytes.blit r.buf r.pos out off k;
      r.pos <- r.pos + k;
      go (off + k))
  in
  go 0
;;

let sr_line r =
  let b = Buffer.create 256 in
  let rec go () =
    if sr_fill r = 0
    then raise End_of_file
    else (
      let c = Bytes.unsafe_get r.buf r.pos in
      r.pos <- r.pos + 1;
      if c = '\n'
      then Buffer.contents b
      else (
        Buffer.add_char b (Char.chr (Char.code c));
        go ()))
  in
  go ()
;;

(* Reads one HTTP/1.1 response head + [Content-Length] body. *)
let http_read_response r =
  let status = ref "" in
  let clen = ref 0 in
  let rec head () =
    let line = String.trim (sr_line r) in
    if line <> ""
    then (
      if !status = "" then status := line;
      let p = "content-length:" in
      if String.length line > String.length p && String.sub line 0 (String.length p) = p
      then
        clen
        := int_of_string
             (String.trim
                (String.sub line (String.length p) (String.length line - String.length p)));
      head ())
  in
  head ();
  !status, sr_take r !clen
;;

let write_all_fd fd s =
  let n = String.length s in
  let rec go off =
    if off < n
    then (
      let k = Unix.write_substring fd s off (n - off) in
      go (off + k))
  in
  go 0
;;

let strong_app =
  App.create ()
  |> App.get "/" (fun _ -> Response.text "root")
  |> App.get "/ping" (fun _ -> Response.text "pong")
  |> App.post "/echo" (fun _ -> Response.text "ok")
;;

type strong_op =
  | Get of string
  | Post of string * int

let strong_send r op =
  let req, want_status, want_body =
    match op with
    | Get p ->
      let body = if p = "/" then "root" else "pong" in
      "GET " ^ p ^ " HTTP/1.1\r\nHost: x\r\n\r\n", "200", body
    | Post (p, len) ->
      ( "POST "
        ^ p
        ^ " HTTP/1.1\r\nHost: x\r\nContent-Length: "
        ^ string_of_int len
        ^ "\r\n\r\n"
        ^ String.make len 'a'
      , "200"
      , "ok" )
  in
  write_all_fd r.fd req;
  let status, body = http_read_response r in
  String.contains status '2' && body = want_body
;;

let strong_gen =
  QCheck.list_size
    (QCheck.Gen.int_range 3 8)
    (QCheck.oneof
       [ QCheck.make (QCheck.Gen.return (Get "/"))
       ; QCheck.make (QCheck.Gen.return (Get "/ping"))
       ; QCheck.map (fun n -> Post ("/echo", n)) (QCheck.int_range 0 400)
       ])
;;

let check_strong port ops =
  let fd = tcp_connect port in
  let r = sock_reader fd in
  let ok = List.for_all (strong_send r) ops in
  Unix.close fd;
  ok
;;

type adv_op =
  | A_valid of string
  | A_big_header
  | A_big_body
  | A_garbage
  | A_disconnect

let adv_name = function
  | A_valid p -> "valid " ^ p
  | A_big_header -> "big_header"
  | A_big_body -> "big_body"
  | A_garbage -> "garbage"
  | A_disconnect -> "disconnect"
;;

let adv_gen =
  QCheck.list_size
    (QCheck.Gen.int_range 3 8)
    (QCheck.oneof
       [ QCheck.map (fun p -> A_valid p) (QCheck.make (QCheck.Gen.return "/"))
       ; QCheck.map (fun p -> A_valid p) (QCheck.make (QCheck.Gen.return "/ping"))
       ; QCheck.make (QCheck.Gen.return A_big_header)
       ; QCheck.make (QCheck.Gen.return A_big_body)
       ; QCheck.make (QCheck.Gen.return A_garbage)
       ; QCheck.make (QCheck.Gen.return A_disconnect)
       ])
;;

let adv_fire port = function
  | A_valid p ->
    let fd = tcp_connect port in
    let req = "GET " ^ p ^ " HTTP/1.1\r\nHost: x\r\n\r\n" in
    write_all_fd fd req;
    let r = read_all_fd fd in
    Unix.close fd;
    find_sub r "200" >= 0
  | A_big_header ->
    let fd = tcp_connect port in
    let pad = String.make 5000 'x' in
    let req = "GET / HTTP/1.1\r\nHost: x\r\nX-Pad: " ^ pad ^ "\r\n\r\n" in
    write_all_fd fd req;
    let r = read_all_fd fd in
    Unix.close fd;
    find_sub r "400" >= 0 || find_sub r "431" >= 0
  | A_big_body ->
    let fd = tcp_connect port in
    let body = String.make 700 'a' in
    let req = "POST /echo HTTP/1.1\r\nHost: x\r\nContent-Length: 700\r\n\r\n" ^ body in
    write_all_fd fd req;
    let r = read_all_fd fd in
    Unix.close fd;
    find_sub r "413" >= 0
  | A_garbage ->
    let fd = tcp_connect port in
    ignore (Unix.write_substring fd "XYZ!\r\n\r\n" 0 8);
    let r = read_all_fd fd in
    Unix.close fd;
    find_sub r "400" >= 0
  | A_disconnect ->
    let fd = tcp_connect port in
    ignore (Unix.write_substring fd "GET / HT" 0 8);
    Unix.close fd;
    true
;;

let check_weak port ops =
  let ok =
    List.for_all
      (fun op ->
         let r = adv_fire port op in
         if not r then Printf.eprintf "weak op failed: %s\n" (adv_name op);
         r)
      ops
  in
  (* health check: server still serves valid requests *)
  let fd = tcp_connect port in
  let req = "GET / HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n" in
  write_all_fd fd req;
  let r = read_all_fd fd in
  Unix.close fd;
  ok && find_sub r "200" >= 0
;;

let%expect_test "shared-server strong + adversary properties (count 20)" =
  let port = probe_port () in
  let stop = Atomic.make false in
  let cfg =
    { Ax_io.Server.default with
      host = "127.0.0.1"
    ; port
    ; workers = 2
    ; max_header_bytes = 4096
    ; max_body_bytes = 512
    ; read_timeout_ms = 2000
    }
  in
  let server =
    Thread.create
      (fun () ->
         ignore (Ax_io.Server.serve ~shutdown:(fun () -> Atomic.get stop) cfg strong_app))
      ()
  in
  Unix.sleepf 0.15;
  QCheck.Test.check_exn
    (QCheck.Test.make ~name:"strong keep-alive" ~count:20 strong_gen (check_strong port));
  QCheck.Test.check_exn
    (QCheck.Test.make ~name:"adversary bursts" ~count:20 adv_gen (check_weak port));
  Atomic.set stop true;
  Thread.join server;
  [%expect {||}]
;;

(* ---------- E7b: deterministic connection state-machine model ---------- *)

let expect_state conn states =
  let st = Ax_io.Connection.state conn in
  assert (List.mem st states);
  (* in_flight must agree with the documented active-state set *)
  let active =
    match st with
    | Ax_io.Connection.Reading_body
    | Ax_io.Connection.Handling
    | Ax_io.Connection.Writing
    | Ax_io.Connection.Streaming -> true
    | Ax_io.Connection.Reading_head
    | Ax_io.Connection.Keep_alive
    | Ax_io.Connection.Closing
    | Ax_io.Connection.Upgraded
    | Ax_io.Connection.Closed -> false
  in
  assert (Ax_io.Connection.in_flight conn = active)
;;

let feed_str conn s =
  let b = Bytes.of_string s in
  Ax_io.Connection.feed conn b ~off:0 ~len:(Bytes.length b)
;;

let read_all_conn conn =
  let buf = Bytes.create 65536 in
  let acc = Buffer.create 4096 in
  let rec loop () =
    let n = Ax_io.Connection.read_out conn buf ~off:0 ~len:(Bytes.length buf) in
    if n > 0
    then (
      Buffer.add_subbytes acc buf 0 n;
      loop ())
  in
  loop ();
  Buffer.contents acc
;;

let%expect_test "connection state machine: keep-alive, close, error paths" =
  let app =
    App.create ()
    |> App.get "/" (fun _ -> Response.text "ok")
    |> App.post "/echo" (fun _ -> Response.text "ok")
  in
  (* keep-alive: partial head stays idle, complete request writes, reuse works *)
  let conn = Ax_io.Connection.create app in
  feed_str conn "GET / HT";
  expect_state conn [ Ax_io.Connection.Reading_head ];
  feed_str conn "TP/1.1\r\nHost: x\r\n";
  expect_state conn [ Ax_io.Connection.Reading_head ];
  feed_str conn "\r\n";
  expect_state conn [ Ax_io.Connection.Writing; Ax_io.Connection.Keep_alive ];
  let r1 = read_all_conn conn in
  expect_state conn [ Ax_io.Connection.Reading_head; Ax_io.Connection.Keep_alive ];
  feed_str conn "GET / HTTP/1.1\r\nHost: x\r\n\r\n";
  expect_state conn [ Ax_io.Connection.Writing; Ax_io.Connection.Keep_alive ];
  let r2 = read_all_conn conn in
  expect_state conn [ Ax_io.Connection.Reading_head; Ax_io.Connection.Keep_alive ];
  assert (find_sub r1 "HTTP/1.1 200" = 0 && find_sub r2 "HTTP/1.1 200" = 0);
  (* Connection: close drains to Closed *)
  feed_str conn "GET / HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n";
  expect_state conn [ Ax_io.Connection.Writing; Ax_io.Connection.Closing ];
  let _r3 = read_all_conn conn in
  expect_state conn [ Ax_io.Connection.Closed ];
  Ax_io.Connection.close conn;
  expect_state conn [ Ax_io.Connection.Closed ];
  (* malformed request: terminal error, one 400, then Closed *)
  let bad = Ax_io.Connection.create app in
  feed_str bad "XYZ!\r\n\r\n";
  assert (Ax_io.Connection.error bad <> None);
  let rb = read_all_conn bad in
  assert (find_sub rb "400" >= 0);
  expect_state bad [ Ax_io.Connection.Closing; Ax_io.Connection.Closed ];
  Ax_io.Connection.close bad;
  expect_state bad [ Ax_io.Connection.Closed ];
  (* oversized body via limits: 413 then Closed *)
  let lim = { Ax_http1.Limits.default with max_body_bytes = 8 } in
  let big = Ax_io.Connection.create ~limits:lim app in
  feed_str
    big
    ("POST /echo HTTP/1.1\r\nHost: x\r\nContent-Length: 100\r\n\r\n" ^ String.make 100 'a');
  let rb2 = read_all_conn big in
  assert (find_sub rb2 "413" >= 0);
  expect_state big [ Ax_io.Connection.Closing; Ax_io.Connection.Closed ];
  Ax_io.Connection.close big;
  print_endline "conn-fsm: keep-alive reuse, close drain, 400/413 terminal paths ok";
  [%expect {| conn-fsm: keep-alive reuse, close drain, 400/413 terminal paths ok |}]
;;

(* ---------- E8: SIGPIPE guard — abrupt client disconnects ---------- *)

let%expect_test "e2e server survives abrupt disconnects (SIGPIPE ignored)" =
  let app = mk_app () in
  let port = probe_port () in
  let stop = Atomic.make false in
  let cfg = { Ax_io.Server.default with host = "127.0.0.1"; port; workers = 2 } in
  let server =
    Thread.create
      (fun () ->
         ignore (Ax_io.Server.serve ~shutdown:(fun () -> Atomic.get stop) cfg app))
      ()
  in
  Unix.sleepf 0.1;
  (* Clients that send a full request then close without reading: the
     server's response write hits a dead socket. With SIGPIPE ignored
     (serve's guard) this surfaces as EPIPE inside the worker, never as
     process-fatal signal death — the health check below proves it. *)
  let req = "GET /ping HTTP/1.1\r\nHost: x\r\n\r\n" in
  for _ = 1 to 60 do
    let fd = tcp_connect port in
    ignore (Unix.write_substring fd req 0 (String.length req));
    Unix.close fd
  done;
  Unix.sleepf 0.3;
  let oks = client_run port in
  Atomic.set stop true;
  Thread.join server;
  Printf.printf "health_oks=%d\n" oks;
  assert (oks = 3);
  [%expect {| health_oks=3 |}]
;;

(* ---------- P1: Date cache, TCP_NODELAY, writev slice writer ---------- *)

let%expect_test "date_cache.format_gmt: epoch vectors and padding" =
  Printf.printf "epoch0=%s\n" (Ax_io.Date_cache.format_gmt 0);
  Printf.printf "1e9=%s\n" (Ax_io.Date_cache.format_gmt 1_000_000_000);
  Printf.printf "y2k=%s\n" (Ax_io.Date_cache.format_gmt 946_684_800);
  let suffix = Ax_io.Date_cache.current_header_suffix () in
  Printf.printf
    "suffix_prefix=%b suffix_suffix=%b\n"
    (String.length suffix > 5 && String.sub suffix 0 5 = "Date:")
    (String.length suffix > 9
     && String.sub suffix (String.length suffix - 9) 9 = " GMT\r\n\r\n");
  [%expect
    {|
    epoch0=Thu, 01 Jan 1970 00:00:00 GMT
    1e9=Sun, 09 Sep 2001 01:46:40 GMT
    y2k=Sat, 01 Jan 2000 00:00:00 GMT
    suffix_prefix=true suffix_suffix=false
    |}]
;;

let conn_roundtrip app path =
  let conn = Ax_io.Connection.create app in
  let req = "GET " ^ path ^ " HTTP/1.1\r\nHost: x\r\n\r\n" in
  Ax_io.Connection.feed conn (Bytes.of_string req) ~off:0 ~len:(String.length req);
  let buf = Bytes.create 4096 in
  let n = Ax_io.Connection.read_out conn buf ~off:0 ~len:4096 in
  Ax_io.Connection.close conn;
  Bytes.sub_string buf 0 n
;;

let%expect_test "response emits Date header; custom Date preserved" =
  let app =
    App.create ()
    |> App.get "/" (fun _ -> Response.text "ok")
    |> App.get "/custom" (fun _ ->
      Response.text ~headers:(Headers.of_list_exn [ "Date", "custom-date" ]) "ok")
  in
  let out = conn_roundtrip app "/" in
  Printf.printf
    "auto_date_count=%d has_gmt=%b\n"
    (count_sub out "Date:")
    (find_sub out "GMT" >= 0);
  let out2 = conn_roundtrip app "/custom" in
  Printf.printf
    "custom_has=%b custom_gmt=%b\n"
    (find_sub out2 "Date: custom-date" >= 0)
    (find_sub out2 "GMT" >= 0);
  [%expect
    {|
    auto_date_count=1 has_gmt=true
    custom_has=true custom_gmt=false
    |}]
;;

let%expect_test "configure_client_socket: TCP_NODELAY set, unix no-op" =
  let tcp = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.set_nonblock tcp;
  Ax_io.Server.configure_client_socket tcp;
  let nodelay = Unix.getsockopt tcp Unix.TCP_NODELAY in
  Unix.close tcp;
  let uds = Unix.socket Unix.PF_UNIX Unix.SOCK_STREAM 0 in
  (* must not raise on non-TCP sockets *)
  Ax_io.Server.configure_client_socket uds;
  Unix.close uds;
  Printf.printf "tcp_nodelay=%b uds_ok=true\n" nodelay;
  assert nodelay;
  [%expect {| tcp_nodelay=true uds_ok=true |}]
;;

(* Deterministic partial-write driver: a mock writer capped at [cap]
   bytes per call consumes the pending_writev arrays via out_advance. *)
let view_prefix d o l n w =
  let b = Buffer.create w in
  let rec go w i =
    if w <= 0 || i >= n
    then ()
    else (
      let k = min w l.(i) in
      Buffer.add_subbytes b d.(i) o.(i) k;
      go (w - k) (i + 1))
  in
  go w 0;
  Buffer.contents b
;;

let drain_mock conn cap =
  let acc = Buffer.create 512 in
  let view = Ax_io.Connection.writev_view conn in
  let d = view.wv_d
  and o = view.wv_o
  and l = view.wv_l in
  let rec loop () =
    let n = Ax_io.Connection.pending_writev conn in
    if n = 0
    then (
      Ax_io.Connection.out_advance conn 0;
      if Ax_io.Connection.readable conn > 0 then loop ())
    else (
      let total = ref 0 in
      for i = 0 to n - 1 do
        total := !total + l.(i)
      done;
      let w = min cap !total in
      Buffer.add_string acc (view_prefix d o l n w);
      Ax_io.Connection.out_advance conn w;
      loop ())
  in
  loop ();
  Buffer.contents acc
;;

let%expect_test "writev slice writer: 7-byte partial writes, byte-exact" =
  let app = App.create () |> App.get "/" (fun _ -> Response.text "hello-ax") in
  let req = "GET / HTTP/1.1\r\nHost: x\r\n\r\n" in
  let expected_conn = Ax_io.Connection.create app in
  Ax_io.Connection.feed
    expected_conn
    (Bytes.of_string req)
    ~off:0
    ~len:(String.length req);
  let ebuf = Bytes.create 4096 in
  let en = Ax_io.Connection.read_out expected_conn ebuf ~off:0 ~len:4096 in
  let expected = Bytes.sub_string ebuf 0 en in
  Ax_io.Connection.close expected_conn;
  (* cap=7 forces mid-slice-1, boundary, mid-Date, mid-body advances *)
  let conn = Ax_io.Connection.create app in
  Ax_io.Connection.feed conn (Bytes.of_string req) ~off:0 ~len:(String.length req);
  let got = drain_mock conn 7 in
  Ax_io.Connection.close conn;
  Printf.printf "byte_exact=%b len=%d\n" (got = expected) (String.length got);
  assert (got = expected);
  [%expect {| byte_exact=true len=124 |}]
;;

let fetch_close port path =
  let fd = tcp_connect port in
  let req = "GET " ^ path ^ " HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n" in
  ignore (Unix.write_substring fd req 0 (String.length req));
  let r = read_all_fd fd in
  Unix.close fd;
  r
;;

let%expect_test "live TCP: small + 512KiB responses byte-exact via writev" =
  let app =
    App.create ()
    |> App.get "/small" (fun _ -> Response.text "tiny")
    |> App.get "/big" (fun _ -> Response.text (String.make (512 * 1024) 'x'))
  in
  let port = probe_port () in
  let stop = Atomic.make false in
  let cfg = { Ax_io.Server.default with host = "127.0.0.1"; port; workers = 2 } in
  let server =
    Thread.create
      (fun () ->
         ignore (Ax_io.Server.serve ~shutdown:(fun () -> Atomic.get stop) cfg app))
      ()
  in
  Unix.sleepf 0.1;
  let small = fetch_close port "/small" in
  let big = fetch_close port "/big" in
  Atomic.set stop true;
  Thread.join server;
  let small_ok =
    find_sub small "HTTP/1.1 200" = 0
    && find_sub small "tiny" >= 0
    && find_sub small "Date:" >= 0
  in
  let big_ok =
    find_sub big "HTTP/1.1 200" = 0
    && String.length big > 512 * 1024
    &&
    let i = String.rindex big 'x' in
    i > 0
  in
  Printf.printf "small_ok=%b big_ok=%b big_len=%d\n" small_ok big_ok (String.length big);
  assert (small_ok && big_ok);
  [%expect {| small_ok=true big_ok=true big_len=524409 |}]
;;

(* Steady-state per-request allocation: warm up once, then measure the
   second identical request to isolate per-request io-side words. *)
let%expect_test "connection.feed steady-state allocation" =
  let payload = "GET /ping HTTP/1.1\r\nHost: x\r\n\r\n" in
  let pbytes = Bytes.of_string payload in
  let plen = Bytes.length pbytes in
  let conn = Ax_io.Connection.create (mk_app ()) in
  let wbuf = Bytes.create 8192 in
  (* warmup: first request pays parser/serializer one-time costs *)
  Ax_io.Connection.feed conn pbytes ~off:0 ~len:plen;
  ignore (Ax_io.Connection.read_out conn wbuf ~off:0 ~len:8192);
  (* measured request: feed -> read_out cycle on a keep-alive conn *)
  let ctrl = alloc_delta (fun () -> ignore (Bytes.create 100)) in
  let feed_words =
    alloc_delta (fun () -> Ax_io.Connection.feed conn pbytes ~off:0 ~len:plen)
  in
  (* confirm the measured feed actually dispatched: output must be pending *)
  let dispatched = Ax_io.Connection.readable conn > 0 in
  let out_words =
    alloc_delta (fun () -> ignore (Ax_io.Connection.read_out conn wbuf ~off:0 ~len:8192))
  in
  Ax_io.Connection.close conn;
  Printf.printf
    "ctrl=%d steady feed=%d read_out=%d dispatched=%b\n"
    ctrl
    feed_words
    out_words
    dispatched;
  assert (ctrl > 0 && feed_words > 0 && out_words = 0 && dispatched);
  [%expect {| ctrl=14 steady feed=136 read_out=0 dispatched=true |}]
;;

(* Attribution for the Audit Receipt: splits the steady-state feed cost
   into http1 parser / core dispatch+handler / http1 serializer words so
   the io/-side remainder is exact. *)
let%expect_test "connection.feed allocation attribution" =
  let payload = "GET /ping HTTP/1.1\r\nHost: x\r\n\r\n" in
  let pbytes = Bytes.of_string payload in
  let plen = Bytes.length pbytes in
  let app = mk_app () in
  (* warmup each stage once *)
  let parser0 = Ax_http1.Request_parser.create () in
  let r0, _ = Ax_http1.Request_parser.feed parser0 ~buf:pbytes ~off:0 ~len:plen in
  (match r0 with
   | Ax_http1.Request_parser.Request (req0, _) ->
     ignore (App.handle app req0);
     ignore
       (Ax_http1.Response_serializer.serialize
          (Response.make Status.ok Headers.empty (Body.of_string "pong")))
   | _ -> failwith "warmup parse failed");
  let parser = Ax_http1.Request_parser.create () in
  let parse_words =
    alloc_delta (fun () ->
      ignore (Ax_http1.Request_parser.feed parser ~buf:pbytes ~off:0 ~len:plen))
  in
  let req =
    let p2 = Ax_http1.Request_parser.create () in
    match fst (Ax_http1.Request_parser.feed p2 ~buf:pbytes ~off:0 ~len:plen) with
    | Ax_http1.Request_parser.Request (r, _) -> r
    | _ -> failwith "parse failed"
  in
  let resp = ref None in
  let handle_words = alloc_delta (fun () -> resp := Some (App.handle app req)) in
  let ser_words =
    alloc_delta (fun () ->
      ignore (Ax_http1.Response_serializer.serialize (Option.get !resp)))
  in
  Printf.printf
    "attribution: parse=%d handle=%d serialize=%d\n"
    parse_words
    handle_words
    ser_words;
  [%expect {| attribution: parse=76 handle=35 serialize=13 |}]
;;

let%expect_test "stream_bodies: pull-based request body over real socket" =
  let app =
    App.create ()
    |> fun app ->
    App.post
      "/echo"
      (fun ctx ->
         let body =
           Ax_types.Body.drain_to_string
             ~max_bytes:50
             (Ax_types.Request.body (Context.request ctx))
         in
         match body with
         | Ok s -> Response.text s
         | Error `Too_large ->
           (match Status.of_int 413 with
            | Some s413 -> Response.text ~status:s413 "too-large"
            | None -> assert false)
         | Error (`Stream_error m) -> Response.text m)
      app
  in
  let port =
    match Ax_io.Listener.create ~host:"127.0.0.1" ~port:0 with
    | Ok l ->
      let p = Ax_io.Listener.port l in
      Ax_io.Listener.close l;
      p
    | Error _ -> failwith "listener probe failed"
  in
  let stop = Atomic.make false in
  let cfg =
    { Ax_io.Server.default with
      host = "127.0.0.1"
    ; port
    ; workers = 1
    ; stream_bodies = true
    }
  in
  let server =
    Thread.create
      (fun () ->
         ignore (Ax_io.Server.serve ~shutdown:(fun () -> Atomic.get stop) cfg app))
      ()
  in
  let rec try_connect retry =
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
        Unix.sleepf 0.02;
        try_connect (retry - 1))
  in
  (* Fragmented writes exercise the incremental body decoder: small
     pieces force the parser to resume mid-line across feeds. *)
  let send_frag ?(frag = true) fd s =
    Unix.setsockopt fd Unix.TCP_NODELAY true;
    let n = String.length s in
    let rec write_all off len =
      if len > 0
      then (
        let k = Unix.write_substring fd s off len in
        write_all (off + k) (len - k))
    in
    let rec go off =
      if off < n
      then
        if frag
        then (
          let k = min 7 (n - off) in
          write_all off k;
          Unix.sleepf 0.002;
          go (off + k))
        else write_all off (n - off)
    in
    go 0
  in
  let send_recv ?frag req =
    match try_connect 250 with
    | None -> "CONNECT-FAIL"
    | Some fd ->
      (try
         send_frag ?frag fd req;
         let resp = read_response fd in
         Unix.close fd;
         resp
       with
       | _ ->
         (try Unix.close fd with
          | _ -> ());
         "IO-FAIL")
  in
  let body_of resp =
    let he = find_sub resp "\r\n\r\n" in
    if he >= 0 then String.sub resp (he + 4) (String.length resp - he - 4) else resp
  in
  (* Fixed-length body, then a second keep-alive request proving the
     drained stream leaves the socket reusable. *)
  let fd =
    match try_connect 250 with
    | Some fd -> fd
    | None -> failwith "connect failed"
  in
  let req1 = "POST /echo HTTP/1.1\r\nHost: x\r\nContent-Length: 11\r\n\r\nhello world" in
  send_frag fd req1;
  let r1 = read_response fd in
  let req2 = "POST /echo HTTP/1.1\r\nHost: x\r\nContent-Length: 5\r\n\r\nchunk" in
  send_frag fd req2;
  let r2 = read_response fd in
  Unix.close fd;
  (* Chunked body with extension + trailer over a fresh connection. *)
  let r3 =
    send_recv
      ("POST /echo HTTP/1.1\r\nHost: x\r\nTransfer-Encoding: chunked\r\n\r\n"
       ^ "5;ext=1\r\nhello\r\n6\r\n world\r\n0\r\nX-T: v\r\n\r\n")
  in
  (* Oversized declared body is rejected by the decoder mid-pull; sent
     unfragmented so the 413 cannot race a still-open upload. *)
  let r4 =
    send_recv
      ~frag:false
      ("POST /echo HTTP/1.1\r\nHost: x\r\nContent-Length: 100\r\n\r\n"
       ^ String.make 100 'x')
  in
  Printf.printf
    "r1-body=%S\nr2-body=%S\nr3-body=%S\nr4-status=%S\n"
    (body_of r1)
    (body_of r2)
    (body_of r3)
    (String.sub r4 0 (min 30 (String.length r4)));
  Atomic.set stop true;
  Thread.join server;
  [%expect
    {|
    r1-body="hello world"
    r2-body="chunk"
    r3-body="hello world"
    r4-status="HTTP/1.1 413 Payload Too Large"
    |}]
;;

(* ---------- Poller-multiplexed WebSocket reactor ---------- *)

let ws_req =
  "GET /ws HTTP/1.1\r\nHost: localhost\r\nUpgrade: websocket\r\n"
  ^ "Connection: Upgrade\r\nSec-WebSocket-Version: 13\r\n"
  ^ "Sec-WebSocket-Key: dGhlIHNhbXBsZSBub25jZQ==\r\n\r\n"
;;

let ws_masked op fin payload =
  Ax.Ws.Frame.encode_masked_client_frame ~opcode:op ~fin ~payload ()
;;

let ws_read_head fd =
  let b = Buffer.create 256 in
  let rec go () =
    let c = Bytes.create 1 in
    (match Unix.read fd c 0 1 with
     | 0 -> raise End_of_file
     | _ -> Buffer.add_char b (Bytes.get c 0));
    if
      Buffer.length b < 4
      || not
           (Buffer.nth b (Buffer.length b - 4) = '\r'
            && Buffer.nth b (Buffer.length b - 3) = '\n'
            && Buffer.nth b (Buffer.length b - 2) = '\r'
            && Buffer.nth b (Buffer.length b - 1) = '\n')
    then go ()
  in
  go ();
  Buffer.contents b
;;

let ws_read_exact fd n =
  let buf = Bytes.create n in
  let rec go off =
    if off >= n
    then Bytes.to_string buf
    else (
      match Unix.read fd buf off (n - off) with
      | 0 -> Bytes.sub_string buf 0 off
      | k -> go (off + k))
  in
  go 0
;;

(* Parses one server frame; returns (opcode, payload). *)
let ws_read_frame fd =
  let h = ws_read_exact fd 2 in
  let b0 = Char.code h.[0]
  and b1 = Char.code h.[1] in
  let op = b0 land 0x0F in
  let len = ref (b1 land 0x7F) in
  if !len = 126
  then (
    let e = ws_read_exact fd 2 in
    len := (Char.code e.[0] lsl 8) lor Char.code e.[1])
  else if !len = 127
  then (
    let e = ws_read_exact fd 8 in
    len := 0;
    for i = 0 to 7 do
      len := (!len lsl 8) lor Char.code e.[i]
    done);
  let payload = ws_read_exact fd !len in
  op, payload
;;

let ws_connect port =
  let fd = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.setsockopt_float fd Unix.SO_RCVTIMEO 15.0;
  Unix.connect fd (Unix.ADDR_INET (Unix.inet_addr_of_string "127.0.0.1", port));
  ignore (Unix.write fd (Bytes.of_string ws_req) 0 (String.length ws_req));
  let head = ws_read_head fd in
  fd, String.sub head 0 12
;;

let ws_send fd s = ignore (Unix.write fd (Bytes.of_string s) 0 (String.length s))

let ws_app () =
  App.create ()
  |> App.get "/ws" (fun ctx ->
    Ax.Ws.upgrade
      (fun ws ->
         let rec loop () =
           match Ax.Ws.recv ws with
           | Some (Ax.Ws.Message (Ax.Ws.Text m)) ->
             ignore (Ax.Ws.send_text ("echo:" ^ m) ws);
             loop ()
           | Some _ -> loop ()
           | None -> ()
         in
         loop ())
      (Context.request ctx))
;;

let%expect_test "ws reactor multiplexes 512 connections on one worker" =
  let stop = Atomic.make false in
  let port = probe_port () in
  let cfg = { Ax_io.Server.default with host = "127.0.0.1"; port; workers = 1 } in
  let server =
    Thread.create
      (fun () ->
         ignore (Ax_io.Server.serve ~shutdown:(fun () -> Atomic.get stop) cfg (ws_app ())))
      ()
  in
  Unix.sleepf 0.05;
  (* Upgrade all 512 clients first: they then sit idle, fully multiplexed. *)
  let conns = Array.init 512 (fun _ -> ws_connect port) in
  let fds = Array.map fst conns in
  let heads = Array.map snd conns in
  let n101 =
    Array.fold_left (fun n h -> if h = "HTTP/1.1 101" then n + 1 else n) 0 heads
  in
  (* Every connection is live simultaneously: fan out one text frame to
     all of them, then collect every echo — proves the single worker
     domain services hundreds of sockets without per-socket Domains. *)
  Array.iteri (fun i fd -> ws_send fd (ws_masked 0x1 true (Printf.sprintf "m%d" i))) fds;
  let bad = ref 0 in
  Array.iteri
    (fun i fd ->
       let op, pay = ws_read_frame fd in
       if op <> 0x1 || pay <> Printf.sprintf "echo:m%d" i then incr bad)
    fds;
  Printf.printf "upgraded=%d bad=%d\n" n101 !bad;
  Array.iter Unix.close fds;
  Atomic.set stop true;
  Thread.join server;
  [%expect {| upgraded=512 bad=0 |}]
;;

let%expect_test "ws reactor ping/pong heartbeat evicts silent peer" =
  let stop = Atomic.make false in
  let port = probe_port () in
  let cfg =
    { Ax_io.Server.default with
      host = "127.0.0.1"
    ; port
    ; workers = 1
    ; ws_ping_interval_ms = 80
    ; ws_pong_timeout_ms = 400
    }
  in
  let server =
    Thread.create
      (fun () ->
         ignore (Ax_io.Server.serve ~shutdown:(fun () -> Atomic.get stop) cfg (ws_app ())))
      ()
  in
  Unix.sleepf 0.05;
  (* Responsive client: answers every Ping with a masked Pong. *)
  let live, live_head = ws_connect port in
  Unix.setsockopt_float live Unix.SO_RCVTIMEO 0.25;
  let pings = ref 0 in
  let deadline = Unix.gettimeofday () +. 1.0 in
  while Unix.gettimeofday () < deadline do
    match
      try Ok (ws_read_frame live) with
      | Unix.Unix_error (Unix.EAGAIN, _, _) | Unix.Unix_error (Unix.EWOULDBLOCK, _, _) ->
        Error ()
    with
    | Error () -> ()
    | Ok (0x9, p) ->
      incr pings;
      ws_send live (ws_masked 0xA true p)
    | Ok _ -> ()
  done;
  (* Still alive after several heartbeat cycles: echo must work. Read
     until the text frame arrives, answering any interleaved Ping. *)
  ws_send live (ws_masked 0x1 true "still");
  let rec await_echo () =
    let op, pay = ws_read_frame live in
    if op = 0x9
    then (
      ws_send live (ws_masked 0xA true pay);
      await_echo ())
    else op, pay
  in
  let live_op, live_pay = await_echo () in
  (* Several heartbeat cycles must have fired during the pump window. *)
  let pings_ok = !pings >= 3 in
  (* Silent client: upgrades then never sends another byte. *)
  let dead, _dead_head = ws_connect port in
  Unix.setsockopt_float dead Unix.SO_RCVTIMEO 3.0;
  Unix.sleepf 1.2;
  (* The reactor evicts the peer: expect the queued Ping, then a Close
     frame (1001), then EOF. *)
  let rec dead_ops acc =
    match
      try Ok (ws_read_frame dead) with
      | _ -> Error ()
    with
    | Ok (0x8, _) -> `Closed (List.rev acc)
    | Ok (op, _) -> dead_ops (op :: acc)
    | Error () -> `Eof (List.rev acc)
  in
  let dead_eof =
    match dead_ops [] with
    | `Closed ops ->
      let s = ws_read_exact dead 1 in
      Printf.sprintf
        "close ops=%s then-%s"
        (String.concat "," (List.map string_of_int ops))
        (if String.length s = 0 then "eof" else "data")
    | `Eof ops ->
      Printf.sprintf
        "eof-before-close ops=%s"
        (String.concat "," (List.map string_of_int ops))
  in
  Printf.printf
    "live-head=%S pings_ok=%b live=%d/%S dead=%s\n"
    live_head
    pings_ok
    live_op
    live_pay
    dead_eof;
  Unix.close live;
  Unix.close dead;
  Atomic.set stop true;
  Thread.join server;
  [%expect
    {| live-head="HTTP/1.1 101" pings_ok=true live=1/"echo:still" dead=close ops=9 then-eof |}]
;;

let%expect_test "ws reactor max_ws_connections rejects excess with 503" =
  let stop = Atomic.make false in
  let port = probe_port () in
  let cfg =
    { Ax_io.Server.default with
      host = "127.0.0.1"
    ; port
    ; workers = 1
    ; max_ws_connections = 2
    }
  in
  let server =
    Thread.create
      (fun () ->
         ignore (Ax_io.Server.serve ~shutdown:(fun () -> Atomic.get stop) cfg (ws_app ())))
      ()
  in
  Unix.sleepf 0.05;
  let a, _ = ws_connect port in
  let b, _ = ws_connect port in
  (* Third upgrade exceeds the cap: refused with 503 before any 101. *)
  let c = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.connect c (Unix.ADDR_INET (Unix.inet_addr_of_string "127.0.0.1", port));
  ignore (Unix.write c (Bytes.of_string ws_req) 0 (String.length ws_req));
  let c_head = ws_read_head c in
  (* Existing sessions are unaffected: both still echo. *)
  ws_send a (ws_masked 0x1 true "one");
  let _, pa = ws_read_frame a in
  ws_send b (ws_masked 0x1 true "two");
  let _, pb = ws_read_frame b in
  Printf.printf "c-status=%S a=%S b=%S\n" (String.sub c_head 0 12) pa pb;
  Unix.close a;
  Unix.close b;
  Unix.close c;
  Atomic.set stop true;
  Thread.join server;
  [%expect {| c-status="HTTP/1.1 503" a="echo:one" b="echo:two" |}]
;;

let%expect_test "run_until stop flag drains keep-alive and sends WS 1001" =
  let stop = Atomic.make false in
  let port = probe_port () in
  let cfg =
    { Ax_io.Server.default with
      host = "127.0.0.1"
    ; port
    ; workers = 1
    ; shutdown_timeout_ms = 2000
    }
  in
  let result = ref "pending" in
  let server =
    Thread.create
      (fun () ->
         result :=
           (match Ax_io.Server.run_until ~stop cfg (ws_app ()) with
           | Ok () -> "ok"
           | Error _ -> "err"))
      ()
  in
  Unix.sleepf 0.05;
  (* Idle HTTP keep-alive connection plus a live upgraded WebSocket. *)
  let http = tcp_connect port in
  let hreq = "GET / HTTP/1.1\r\nHost: x\r\n\r\n" in
  ignore (Unix.write http (Bytes.of_string hreq) 0 (String.length hreq));
  let ws, ws_head = ws_connect port in
  Atomic.set stop true;
  Thread.join server;
  let result = !result in
  (* The drained keep-alive socket is closed: the pending 404 response is
     followed by EOF. *)
  let http_resp = read_all_fd http in
  let http_404 = find_sub http_resp "404" >= 0 in
  (* The reactor flushes a 1001 Going Away close frame before teardown. *)
  let ws_op, ws_payload = ws_read_frame ws in
  let ws_code =
    if String.length ws_payload >= 2
    then (Char.code ws_payload.[0] lsl 8) lor Char.code ws_payload.[1]
    else -1
  in
  Printf.printf
    "result=%s http404=%b ws_head=%S ws_op=%d ws_code=%d\n"
    result http_404 (String.sub ws_head 0 12) ws_op ws_code;
  Unix.close http;
  Unix.close ws;
  [%expect
    {| result=ok http404=true ws_head="HTTP/1.1 101" ws_op=8 ws_code=1001 |}]
;;

let%expect_test "graceful shutdown drains ws 1001 and idle http via run_until" =
  let stop = Atomic.make false in
  let port = probe_port () in
  let cfg =
    { Ax_io.Server.default with
      host = "127.0.0.1"
    ; port
    ; workers = 1
    ; shutdown_timeout_ms = 3000
    }
  in
  let app =
    App.create ()
    |> App.get "/ping" (fun _ -> Response.text "pong")
    |> App.get "/ws" (fun ctx ->
      Ax.Ws.upgrade
        (fun ws ->
           let rec loop () =
             match Ax.Ws.recv ws with
             | Some _ -> loop ()
             | None -> ()
           in
           loop ())
        (Context.request ctx))
  in
  let serve_result = ref "pending" in
  let server =
    Thread.create
      (fun () ->
         serve_result
         := match Ax_io.Server.run_until ~stop cfg app with
            | Ok () -> "Ok"
            | Error _ -> "Err")
      ()
  in
  Unix.sleepf 0.05;
  (* Idle keep-alive HTTP client + live WebSocket client. *)
  let http = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.setsockopt_float http Unix.SO_RCVTIMEO 3.0;
  Unix.connect http (Unix.ADDR_INET (Unix.inet_addr_of_string "127.0.0.1", port));
  let req = "GET /ping HTTP/1.1\r\nHost: x\r\n\r\n" in
  ignore (Unix.write http (Bytes.of_string req) 0 (String.length req));
  let http_head = ws_read_head http in
  let http_body4 = ws_read_exact http 4 in
  let resp1 = http_head ^ http_body4 in
  let pong = String.length resp1 >= 12 && String.sub resp1 0 12 = "HTTP/1.1 200" in
  let ws, ws_head = ws_connect port in
  Unix.setsockopt_float ws Unix.SO_RCVTIMEO 3.0;
  (* Flip the cooperative stop: drain must send the WS close frame and
     close the idle HTTP connection, then run_until returns. *)
  Atomic.set stop true;
  let rec ws_close_code acc =
    match
      try Ok (ws_read_frame ws) with
      | _ -> Error ()
    with
    | Ok (0x8, pay) ->
      let code =
        if String.length pay >= 2
        then (Char.code pay.[0] lsl 8) lor Char.code pay.[1]
        else -1
      in
      `Close code
    | Ok (_, _) -> ws_close_code (acc + 1)
    | Error () -> `Eof acc
  in
  let ws_result = ws_close_code 0 in
  let http_eof =
    try
      let s = ws_read_exact http 1 in
      if String.length s = 0 then "eof" else "data"
    with
    | Unix.Unix_error _ -> "timeout"
    | _ -> "error"
  in
  Thread.join server;
  Printf.printf
    "pong=%b ws-head=%S ws=%s http=%s serve=%s\n"
    pong
    ws_head
    (match ws_result with
     | `Close c -> Printf.sprintf "close:%d" c
     | `Eof n -> Printf.sprintf "eof-after-%d-frames" n)
    http_eof
    !serve_result;
  Unix.close http;
  Unix.close ws;
  [%expect {| pong=true ws-head="HTTP/1.1 101" ws=close:1001 http=eof serve=Ok |}]
;;
