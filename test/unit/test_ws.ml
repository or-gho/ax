open Ax

(* ---------- helpers ---------- *)

let opcode_text = 0x1
let opcode_binary = 0x2
let opcode_cont = 0x0
let opcode_close = 0x8
let opcode_ping = 0x9
let opcode_pong = 0xA

let masked op fin payload =
  Ws.Frame.encode_masked_client_frame ~opcode:op ~fin ~payload ()
;;

let feed_string ?limits d s =
  let b = Bytes.of_string s in
  Ws.Decoder.feed d b ~off:0 ~len:(Bytes.length b)
;;

(* In-memory transport for Conn tests. *)
type mem =
  { mutable ib : bytes
  ; mutable io : int
  ; mutable ilen : int
  ; ob : Buffer.t
  ; mutable closed : bool
  }

let mem_create () =
  { ib = Bytes.empty; io = 0; ilen = 0; ob = Buffer.create 256; closed = false }
;;

let mem_push m s =
  (* Append [s] to the unread portion only — consumed bytes are dropped. *)
  let unread = m.ilen - m.io in
  let nb = Bytes.create (unread + String.length s) in
  Bytes.blit m.ib m.io nb 0 unread;
  Bytes.blit_string s 0 nb unread (String.length s);
  m.ib <- nb;
  m.io <- 0;
  m.ilen <- unread + String.length s
;;

let mem_transport m =
  { Ax_types.Response.read =
      (fun buf off len ->
        let avail = m.ilen - m.io in
        if avail <= 0
        then 0
        else (
          let n = min len avail in
          Bytes.blit m.ib m.io buf off n;
          m.io <- m.io + n;
          n))
  ; write = (fun s -> Buffer.add_string m.ob s)
  ; close = (fun () -> m.closed <- true)
  }
;;

let ws_request ?headers path =
  let extra =
    match headers with
    | Some h -> h
    | None -> []
  in
  Request.get
    path
    ~headers:
      (Headers.of_list_exn
         (extra
          @ [ "host", "localhost"
            ; "upgrade", "websocket"
            ; "connection", "Upgrade"
            ; "sec-websocket-version", "13"
            ; "sec-websocket-key", "dGhlIHNhbXBsZSBub25jZQ=="
            ]))
;;

(* ---------- handshake ---------- *)

let%expect_test "RFC 6455 accept key vector" =
  Printf.printf "%S\n" (Ws.Handshake.accept_key "dGhlIHNhbXBsZSBub25jZQ==");
  [%expect {| "s3pPLMBiTxaQ9kYGzzhZRbK+xOo=" |}]
;;

let%expect_test "handshake validation matrix" =
  let good = ws_request "/ws" in
  let cases =
    [ "good", Ws.Handshake.validate good
    ; "http10", Ws.Handshake.validate (ws_request "/ws")
    ; "no upgrade", Ws.Handshake.validate (ws_request ~headers:[ "upgrade", "h2c" ] "/ws")
    ; ( "version 12"
      , Ws.Handshake.validate
          (ws_request ~headers:[ "sec-websocket-version", "12" ] "/ws") )
    ; ( "bad key"
      , Ws.Handshake.validate (ws_request ~headers:[ "sec-websocket-key", "!!!" ] "/ws") )
    ]
  in
  List.iter
    (fun (name, v) ->
       match v with
       | Ws.Handshake.Accept a -> Printf.printf "%s: Accept %S\n" name a
       | Ws.Handshake.Bad_request m -> Printf.printf "%s: 400 %s\n" name m
       | Ws.Handshake.Upgrade_required -> Printf.printf "%s: 426\n" name)
    cases;
  [%expect
    {|
    good: Accept "s3pPLMBiTxaQ9kYGzzhZRbK+xOo="
    http10: Accept "s3pPLMBiTxaQ9kYGzzhZRbK+xOo="
    no upgrade: 400 missing or invalid Upgrade header
    version 12: 426
    bad key: 400 missing or invalid Sec-WebSocket-Key
    |}]
;;

let%expect_test "version 12 yields 426 with Sec-WebSocket-Version: 13" =
  let req = ws_request ~headers:[ "sec-websocket-version", "12" ] "/ws" in
  let resp = Ws.upgrade ignore req in
  Printf.printf "status=%d\n" (Status.code (Response.status resp));
  Printf.printf
    "swv=%S\n"
    (match Headers.get (Response.headers resp) "sec-websocket-version" with
     | Some v -> v
     | None -> "<none>");
  [%expect
    {|
    status=426
    swv="13"
    |}]
;;

let%expect_test "subprotocol negotiation" =
  let req = ws_request ~headers:[ "sec-websocket-protocol", "chat, superchat" ] "/ws" in
  (match Ws.Handshake.select_subprotocol [ "superchat"; "other" ] req with
   | Ok sp ->
     Printf.printf
       "picked=%s\n"
       (match sp with
        | Some x -> x
        | None -> "<none>")
   | Error m -> Printf.printf "err=%s\n" m);
  (match Ws.Handshake.select_subprotocol [ "nomatch" ] req with
   | Ok sp ->
     Printf.printf
       "picked2=%s\n"
       (match sp with
        | Some x -> x
        | None -> "<none>")
   | Error m -> Printf.printf "err2=%s\n" m);
  (match Ws.Handshake.select_subprotocol [ "a" ] (ws_request "/ws") with
   | Ok sp ->
     Printf.printf
       "none=%s\n"
       (match sp with
        | Some x -> x
        | None -> "<none>")
   | Error m -> Printf.printf "err3=%s\n" m);
  [%expect
    {|
    picked=superchat
    err2=no common Sec-WebSocket-Protocol
    none=<none>
    |}]
;;

let%expect_test "upgrade returns 101 wired to handler" =
  let resp = Ws.upgrade ignore (ws_request "/ws") in
  Printf.printf "status=%d\n" (Status.code (Response.status resp));
  Printf.printf
    "accept=%S\n"
    (match Headers.get (Response.headers resp) "sec-websocket-accept" with
     | Some v -> v
     | None -> "<none>");
  Printf.printf "handler=%b\n" (Response.upgrade_handler resp <> None);
  [%expect
    {|
    status=101
    accept="s3pPLMBiTxaQ9kYGzzhZRbK+xOo="
    handler=true
    |}]
;;

(* ---------- frame codec ---------- *)

let%expect_test "server frames are unmasked at all length boundaries" =
  let p5 = Ws.Frame.encode_text "hello" in
  let p200 = Ws.Frame.encode_text (String.make 200 'a') in
  let p70000 = Ws.Frame.encode_binary (String.make 70000 'b') in
  let b1 s = Char.code s.[1] land 0x80 in
  Printf.printf
    "t5 len=%d mask=%d ext=%d\n"
    (String.length p5)
    (b1 p5)
    (Char.code p5.[1] land 0x7F);
  Printf.printf "t200 len=%d ext=%d\n" (String.length p200) (Char.code p200.[1] land 0x7F);
  Printf.printf
    "b70000 len=%d ext=%d\n"
    (String.length p70000)
    (Char.code p70000.[1] land 0x7F);
  Printf.printf "t200 hdr=%S\n" (String.sub p200 0 4);
  [%expect
    {|
    t5 len=7 mask=0 ext=5
    t200 len=204 ext=126
    b70000 len=70010 ext=127
    t200 hdr="\129~\000\200"
    |}]
;;

let%expect_test "masked client frame round-trips through decoder" =
  let d = Ws.Decoder.create () in
  let wire =
    Ws.Frame.encode_masked_client_frame ~opcode:opcode_text ~fin:true ~payload:"hi" ()
  in
  (match feed_string d wire with
   | Ok evs ->
     List.iter
       (function
         | Ws.Message (Ws.Text s) -> Printf.printf "msg=%S\n" s
         | _ -> Printf.printf "other\n")
       evs
   | Error (c, r) -> Printf.printf "err %d %s\n" (Ws.code_to_int c) r);
  [%expect {| msg="hi" |}]
;;

let%expect_test "decoder protocol violations" =
  let cases =
    [ "unmasked text", Ws.Frame.encode_text "x", Ws.Protocol_error
    ; "rsv1 set", "\xC1\x80\x00\x00\x00\x00\x00\x00x", Ws.Protocol_error
    ; "nonminimal 126", "\x81\xFE\x00\x05\x01\x02\x03\x04\x05abcde", Ws.Protocol_error
    ; "close 1-byte payload", masked opcode_close true "\x55", Ws.Protocol_error
    ; "oversized ping", masked opcode_ping true (String.make 126 'p'), Ws.Protocol_error
    ; "invalid utf8 text", masked opcode_text true "\xFF\xFE", Ws.Invalid_payload
    ; "close code 1005", masked opcode_close true "\x03\xED", Ws.Protocol_error
    ; "orphan continuation", masked opcode_cont true "x", Ws.Protocol_error
    ]
  in
  List.iter
    (fun (name, wire, expect) ->
       let d = Ws.Decoder.create () in
       match feed_string d wire with
       | Error (code, _) ->
         Printf.printf
           "%s: %s\n"
           name
           (if code = expect
            then "ok"
            else Printf.sprintf "WRONG:%d" (Ws.code_to_int code))
       | Ok _ -> Printf.printf "%s: ACCEPTED!\n" name)
    cases;
  [%expect
    {|
    unmasked text: ok
    rsv1 set: ok
    nonminimal 126: ok
    close 1-byte payload: ok
    oversized ping: ok
    invalid utf8 text: ok
    close code 1005: ok
    orphan continuation: ok
    |}]
;;

let%expect_test "fragmented message with interleaved ping" =
  let d = Ws.Decoder.create () in
  let f1 =
    Ws.Frame.encode_masked_client_frame ~opcode:opcode_text ~fin:false ~payload:"Hel" ()
  in
  let ping =
    Ws.Frame.encode_masked_client_frame ~opcode:opcode_ping ~fin:true ~payload:"pz" ()
  in
  let f2 =
    Ws.Frame.encode_masked_client_frame ~opcode:opcode_cont ~fin:true ~payload:"lo" ()
  in
  let all = f1 ^ ping ^ f2 in
  (match feed_string d all with
   | Ok evs ->
     List.iter
       (function
         | Ws.Ping p -> Printf.printf "ping=%S\n" p
         | Ws.Message (Ws.Text s) -> Printf.printf "text=%S\n" s
         | e -> Printf.printf "other %s\n" (Ws.event_to_debug_string e))
       evs
   | Error (c, r) -> Printf.printf "err\n");
  [%expect
    {|
    ping="pz"
    text="Hello"
    |}]
;;

(* ---------- Conn over in-memory transport ---------- *)

let%expect_test "conn auto-pong and close echo" =
  let m = mem_create () in
  let c = Ws.of_transport (mem_transport m) in
  mem_push
    m
    (Ws.Frame.encode_masked_client_frame ~opcode:opcode_ping ~fin:true ~payload:"yo" ());
  (match Ws.recv c with
   | Some (Ws.Ping p) -> Printf.printf "got ping %S\n" p
   | _ -> Printf.printf "no ping\n");
  Printf.printf "out1=%S\n" (Buffer.contents m.ob);
  Buffer.clear m.ob;
  mem_push
    m
    (Ws.Frame.encode_masked_client_frame ~opcode:opcode_close ~fin:true ~payload:"" ());
  (match Ws.recv c with
   | Some (Ws.Close x) -> Printf.printf "got close\n"
   | _ -> Printf.printf "no close\n");
  Printf.printf "out2=%S\n" (Buffer.contents m.ob);
  (match Ws.recv c with
   | None -> Printf.printf "then None\n"
   | Some _ -> Printf.printf "then Some!\n");
  Printf.printf
    "send=%s\n"
    (match Ws.send_text "x" c with
     | Error _ -> "err"
     | Ok () -> "ok");
  [%expect
    {|
    got ping "yo"
    out1="\138\002yo"
    got close
    out2="\136\000"
    then None
    send=err
    |}]
;;

(* ---------- QCheck properties ---------- *)

let gen_payload_size =
  QCheck.oneof_weighted
    [ 1, QCheck.int_range 0 125
    ; 1, QCheck.int_range 126 1000
    ; 1, QCheck.int_range 65536 70000
    ]
;;

let gen_ascii =
  QCheck.map
    (fun n -> String.init n (fun i -> Char.chr (32 + (((i * 7) + n) mod 95))))
    gen_payload_size
;;

let%expect_test "text and binary round-trip across length boundaries" =
  QCheck.Test.check_exn
    (QCheck.Test.make
       ~name:"ws round-trip"
       (QCheck.pair
          (QCheck.pair QCheck.bool gen_ascii)
          (QCheck.list (QCheck.int_range 1 17)))
       (fun ((is_text, payload), chunks) ->
          let op = if is_text then opcode_text else opcode_binary in
          let wire = masked op true payload in
          let d = Ws.Decoder.create () in
          let b = Bytes.of_string wire in
          let len = Bytes.length b in
          let sizes =
            match chunks with
            | [] -> [ 7 ]
            | _ -> chunks
          in
          let rec go off i acc =
            if off >= len
            then Ok (List.concat (List.rev acc))
            else (
              let chunk = List.nth sizes (i mod List.length sizes) in
              let n = min chunk (len - off) in
              match Ws.Decoder.feed d b ~off ~len:n with
              | Error _ -> Error ()
              | Ok evs -> go (off + n) (i + 1) (evs :: acc))
          in
          match go 0 0 [] with
          | Error () -> false
          | Ok evs ->
            (match evs with
             | [ Ws.Message (Ws.Text s) ] when is_text -> s = payload
             | [ Ws.Message (Ws.Binary s) ] when not is_text -> s = payload
             | _ -> false)));
  [%expect {| |}]
;;

let%expect_test "invalid utf-8 text always fails 1007" =
  QCheck.Test.check_exn
    (QCheck.Test.make ~name:"ws utf8 rejection" QCheck.string (fun s ->
       let payload =
         if String.length s = 0 then "\xFF" else String.sub s 0 (min 8 (String.length s))
       in
       if String.is_valid_utf_8 payload
       then true
       else (
         let d = Ws.Decoder.create () in
         match feed_string d (masked opcode_text true payload) with
         | Error (Ws.Invalid_payload, _) -> true
         | _ -> false)));
  [%expect {| |}]
;;

(* ---------- in-memory Connection upgrade path ---------- *)

let%expect_test "connection upgrade drains pipelined frame bytes" =
  let app =
    App.create () |> App.get "/ws" (fun ctx -> Ws.upgrade ignore (Context.request ctx))
  in
  let conn = Ax_io.Connection.create ~limits:Ax_http1.Limits.default app in
  let req =
    "GET /ws HTTP/1.1\r\nHost: localhost\r\nUpgrade: websocket\r\n"
    ^ "Connection: Upgrade\r\nSec-WebSocket-Version: 13\r\n"
    ^ "Sec-WebSocket-Key: dGhlIHNhbXBsZSBub25jZQ==\r\n\r\n"
  in
  let first_frame = masked opcode_text true "pipelined" in
  let buf = Bytes.of_string (req ^ first_frame) in
  Ax_io.Connection.feed conn buf ~off:0 ~len:(Bytes.length buf);
  let out = Bytes.create 65536 in
  let rec drain () =
    if Ax_io.Connection.readable conn > 0
    then (
      let n = Ax_io.Connection.read_out conn out ~off:0 ~len:(Bytes.length out) in
      ignore n;
      drain ())
  in
  drain ();
  Printf.printf
    "state=%s\n"
    (match Ax_io.Connection.state conn with
     | Ax_io.Connection.Upgraded -> "Upgraded"
     | _ -> "other");
  (match Ax_io.Connection.take_upgrade conn with
   | Some fn ->
     let tr = mem_transport (mem_create ()) in
     fn tr;
     Printf.printf "handler-ran\n"
   | None -> Printf.printf "no-upgrade\n");
  let leftover = Ax_io.Connection.take_input conn in
  Printf.printf "leftover-len=%d\n" (Bytes.length leftover);
  [%expect
    {|
    state=Upgraded
    handler-ran
    leftover-len=15
    |}]
;;

(* ---------- real TCP E2E ---------- *)

let read_exact fd n =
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

let read_head fd =
  let b = Buffer.create 256 in
  let rec go () =
    let c = Bytes.create 1 in
    (match Unix.read fd c 0 1 with
     | 0 -> ()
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

(* Parses one server frame; returns (fin, opcode, payload). *)
let read_frame fd =
  let h = read_exact fd 2 in
  let b0 = Char.code h.[0]
  and b1 = Char.code h.[1] in
  let fin = b0 land 0x80 <> 0
  and op = b0 land 0x0F in
  let len = ref (b1 land 0x7F) in
  if !len = 126
  then (
    let e = read_exact fd 2 in
    len := (Char.code e.[0] lsl 8) lor Char.code e.[1])
  else if !len = 127
  then (
    let e = read_exact fd 8 in
    len := 0;
    for i = 0 to 7 do
      len := (!len lsl 8) lor Char.code e.[i]
    done);
  let payload = read_exact fd !len in
  fin, op, payload
;;

let%expect_test "e2e websocket over real TCP with pipelined first frame" =
  let stop = Atomic.make false in
  let app =
    App.create ()
    |> App.get "/ws" (fun ctx ->
      Ws.upgrade
        (fun ws ->
           let rec loop () =
             match Ws.recv ws with
             | Some (Ws.Message (Ws.Text m)) ->
               ignore (Ws.send_text ("echo:" ^ m) ws);
               loop ()
             | Some _ -> loop ()
             | None -> ()
           in
           loop ())
        (Context.request ctx))
  in
  (* Grab a free port via a throwaway listener. *)
  let port =
    match Ax_io.Listener.create ~host:"127.0.0.1" ~port:0 with
    | Error _ -> -1
    | Ok l ->
      let p = Ax_io.Listener.port l in
      Ax_io.Listener.close l;
      p
  in
  let cfg = { Ax_io.Server.default with host = "127.0.0.1"; port; workers = 1 } in
  let server =
    Thread.create
      (fun () ->
         ignore (Ax_io.Server.serve ~shutdown:(fun () -> Atomic.get stop) cfg app))
      ()
  in
  Unix.sleepf 0.05;
  let fd = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.connect fd (Unix.ADDR_INET (Unix.inet_addr_of_string "127.0.0.1", port));
  let req =
    "GET /ws HTTP/1.1\r\nHost: localhost\r\nUpgrade: websocket\r\n"
    ^ "Connection: Upgrade\r\nSec-WebSocket-Version: 13\r\n"
    ^ "Sec-WebSocket-Key: dGhlIHNhbXBsZSBub25jZQ==\r\n\r\n"
  in
  (* Upgrade request AND first masked frame in ONE write. *)
  let first = masked opcode_text true "pipelined" in
  ignore (Unix.write fd (Bytes.of_string (req ^ first)) 0 (String.length (req ^ first)));
  let head = read_head fd in
  Printf.printf "head-status=%S\n" (String.sub head 0 12);
  (* The pipelined frame should already have produced an echo. *)
  let fin1, op1, pay1 = read_frame fd in
  Printf.printf "f1 op=%d pay=%S\n" op1 pay1;
  (* Ping -> Pong, then text -> echo. *)
  let ping = masked opcode_ping true "hi" in
  ignore (Unix.write fd (Bytes.of_string ping) 0 (String.length ping));
  let _, op2, pay2 = read_frame fd in
  Printf.printf "pong op=%d pay=%S\n" op2 pay2;
  let msg = masked opcode_text true "yo" in
  ignore (Unix.write fd (Bytes.of_string msg) 0 (String.length msg));
  let _, op3, pay3 = read_frame fd in
  Printf.printf "echo op=%d pay=%S\n" op3 pay3;
  (* Close handshake. *)
  let cls = masked opcode_close true "" in
  ignore (Unix.write fd (Bytes.of_string cls) 0 (String.length cls));
  let _, op4, _ = read_frame fd in
  Printf.printf "close op=%d\n" op4;
  Unix.close fd;
  Atomic.set stop true;
  Thread.join server;
  Printf.printf "fin=%b\n" fin1;
  [%expect
    {|
    head-status="HTTP/1.1 101"
    f1 op=1 pay="echo:pipelined"
    pong op=10 pay="hi"
    echo op=1 pay="echo:yo"
    close op=8
    fin=true
    |}]
;;

(* ---------- allocation budget (OxCaml) ---------- *)

(* Same phantom-offset correction as test_http1's [alloc_delta]: bracket
   [f] with a second null measurement and subtract it. *)
let alloc_delta f =
  let a = (Gc.quick_stat ()).Gc.minor_words in
  f ();
  let b = (Gc.quick_stat ()).Gc.minor_words in
  let c = (Gc.quick_stat ()).Gc.minor_words in
  let d = (Gc.quick_stat ()).Gc.minor_words in
  int_of_float (b -. a) - int_of_float (d -. c)

let%expect_test "frame codec + decoder allocation budget" =
  (* Warmup: decoder first-call state and frame paths. *)
  let dw = Ws.Decoder.create () in
  let w0 =
    Ws.Frame.encode_masked_client_frame ~opcode:opcode_text ~fin:true ~payload:"hi" ()
  in
  ignore (Ws.Decoder.feed dw (Bytes.of_string w0) ~off:0 ~len:(String.length w0));
  ignore (Ws.Frame.encode_text "hello");
  ignore (Ws.Frame.encode_close ~code:Ws.Going_away ~reason:"bye" ());
  let enc_text =
    let s = ref "" in
    let w = alloc_delta (fun () -> s := Ws.Frame.encode_text "hello") in
    ignore !s;
    w
  in
  let enc_close =
    let s = ref "" in
    let w =
      alloc_delta (fun () -> s := Ws.Frame.encode_close ~code:Ws.Going_away ~reason:"bye" ())
    in
    ignore !s;
    w
  in
  let d = Ws.Decoder.create () in
  let wire =
    Bytes.of_string
      (Ws.Frame.encode_masked_client_frame ~opcode:opcode_text ~fin:true ~payload:"hi" ())
  in
  let feed_words, evs =
    let r = ref (Error (Ws.Internal_error, "unrun")) in
    let w =
      alloc_delta (fun () -> r := Ws.Decoder.feed d wire ~off:0 ~len:(Bytes.length wire))
    in
    (w, !r)
  in
  (match evs with
   | Ok [ Ws.Message (Ws.Text "hi") ] -> ()
   | _ -> failwith "unexpected decode result");
  Printf.printf "enc_text.words=%d enc_close.words=%d feed.words=%d\n"
    enc_text enc_close feed_words;
  [%expect {| enc_text.words=2 enc_close.words=2 feed.words=18 |}]
;;
(* ---------- Ax.Test in-memory client ---------- *)
let%expect_test "Ax.Test.ws_connect handshake and echo" =
  let app =
    App.create ()
    |> App.get "/ws" (fun ctx ->
      Ws.upgrade
        (fun ws ->
           let rec loop () =
             match Ws.recv ws with
             | Some (Ws.Message (Ws.Text m)) ->
               ignore (Ws.send_text ("echo:" ^ m) ws);
               loop ()
             | Some _ -> loop ()
             | None -> ()
           in
           loop ())
        (Context.request ctx))
  in
  let c = Test.ws_connect ~path:"/ws" app in
  Test.ws_send_text c "hello";
  (match Test.ws_recv c with
   | Some (Ws.Message (Ws.Text m)) -> Printf.printf "got=%S\n" m
   | e -> Printf.printf "unexpected %s\n" (Ws.event_to_debug_string (Option.get e)));
  Test.ws_ping ~payload:"pz" c ();
  (match Test.ws_recv c with
   | Some (Ws.Pong p) -> Printf.printf "pong=%S\n" p
   | e -> Printf.printf "unexpected2 %s\n" (Ws.event_to_debug_string (Option.get e)));
  Test.ws_close c;
  (match Test.ws_recv c with
   | Some (Ws.Close _) -> Printf.printf "closed\n"
   | None -> Printf.printf "eof\n"
   | Some e -> Printf.printf "unexpected3 %s\n" (Ws.event_to_debug_string e));
  [%expect
    {|
    got="echo:hello"
    pong="pz"
    eof
    |}]
;;
