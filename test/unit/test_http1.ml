open Ax_http1
open Ax_types

(* ---------- helpers ---------- *)

type outcome =
  | ORequest of Ax_types.Request.t
  | OError of Ax_types.Error.t
  | OIncomplete

let run_request ?(sizes = []) ?limits buf =
  let parser = Request_parser.create ?limits () in
  let len = Bytes.length buf in
  let rec go parser pos sizes =
    if pos >= len then OIncomplete
    else
      let n, sizes' =
        match sizes with
        | [] -> len - pos, []
        | s :: rest -> min s (len - pos), rest
      in
      let res, consumed = Request_parser.feed parser ~buf ~off:pos ~len:n in
      match res with
      | Request_parser.Need_more_bytes p -> go p (pos + consumed) sizes'
      | Request_parser.Request (req, _) -> ORequest req
      | Request_parser.Error e -> OError e
  in
  go parser 0 sizes

let same_outcome a b =
  match a, b with
  | ORequest r1, ORequest r2 ->
    Ax_types.Request.to_debug_string r1 = Ax_types.Request.to_debug_string r2
    &&
    (match Ax_types.Body.take (Ax_types.Request.body r1), Ax_types.Body.take (Ax_types.Request.body r2) with
     | Some s1, Some s2 -> s1 = s2
     | None, None -> true
     | _ -> false)
  | OError e1, OError e2 -> Ax_types.Error.to_debug_string e1 = Ax_types.Error.to_debug_string e2
  | OIncomplete, OIncomplete -> true
  | _ -> false

let contains_sub s sub =
  let n = String.length sub and m = String.length s in
  let rec go i = i + n <= m && (String.sub s i n = sub || go (i + 1)) in
  go 0

(* ---------- snapshot tests ---------- *)

let%expect_test "parse simple GET request" =
  let wire = "GET /users/42?id=1 HTTP/1.1\r\nHost: example.com\r\nAccept: text/html\r\n\r\n" in
  let buf = Bytes.of_string wire in
  let parser = Request_parser.create () in
  (match Request_parser.feed parser ~buf ~off:0 ~len:(Bytes.length buf) with
   | (Request_parser.Request (req, _), _) ->
     Printf.printf "method=%s\n" (Method.to_string (Request.method_ req));
     Printf.printf "target=%s\n" (Request.Target.to_debug_string (Request.target req));
     Printf.printf "version=%s\n" (Version.to_string (Request.version req));
     Printf.printf "headers:\n%s\n" (Headers.to_debug_string (Request.headers req));
     Printf.printf "body_len=%d\n" (Body.length (Request.body req))
   | (Request_parser.Need_more_bytes _, _) -> print_endline "need more"
   | (Request_parser.Error e, _) -> Printf.printf "error: %s\n" (Error.to_debug_string e));
  [%expect
    {|
    method=GET
    target=Target.make "/users/42" "id=1"
    version=HTTP/1.1
    headers:
    Headers.of_list [("Host", "example.com"); ("Accept", "text/html")]
    body_len=0
    |}]

let%expect_test "incremental feed returns Need_more then Request" =
  let wire = "POST /submit HTTP/1.1\r\nHost: x\r\nContent-Length: 5\r\n\r\nhello" in
  let buf = Bytes.of_string wire in
  let parser = Request_parser.create () in
  let res1, c1 = Request_parser.feed parser ~buf ~off:0 ~len:10 in
  (match res1 with
   | Request_parser.Need_more_bytes p ->
     Printf.printf "first feed consumed=%d need_more\n" c1;
     let rec finish p pos =
       if pos >= Bytes.length buf then print_endline "incomplete"
       else
         let res, c = Request_parser.feed p ~buf ~off:pos ~len:(Bytes.length buf - pos) in
         match res with
         | Request_parser.Request (req, _) ->
           Printf.printf "done body=%S\n" (match Body.take (Request.body req) with Some s -> s | None -> "?")
         | Request_parser.Need_more_bytes p' -> finish p' (pos + c)
         | Request_parser.Error e -> Printf.printf "error: %s\n" (Error.to_debug_string e)
     in
     finish p (0 + c1)
   | _ -> print_endline "unexpected");
  [%expect
    {|first feed consumed=10 need_more
done body="hello"
    |}]

let%expect_test "chunked body with trailer and extension" =
  let wire =
    "POST /up HTTP/1.1\r\nHost: x\r\nTransfer-Encoding: chunked\r\n\r\n" ^
    "4;ext=1\r\nWiki\r\n5\r\npedia\r\n0\r\nX-Trailer: done\r\n\r\n"
  in
  let buf = Bytes.of_string wire in
  let parser = Request_parser.create () in
  (match Request_parser.feed parser ~buf ~off:0 ~len:(Bytes.length buf) with
   | (Request_parser.Request (req, _), _) ->
     Printf.printf "body=%S\n" (match Body.take (Request.body req) with Some s -> s | None -> "?")
   | (Request_parser.Need_more_bytes _, _) -> print_endline "need more"
   | (Request_parser.Error e, _) -> Printf.printf "error: %s\n" (Error.to_debug_string e));
  [%expect {|body="Wikipedia"|}]

let%expect_test "malformed inputs" =
  let cases =
    [ ("bare LF", "GET / HTTP/1.1\nHost: x\n\n");
      ("bad method", "G@T / HTTP/1.1\r\n\r\n");
      ("CL+TE conflict", "POST / HTTP/1.1\r\nContent-Length: 5\r\nTransfer-Encoding: chunked\r\n\r\n0\r\n\r\n");
      ("dup CL", "POST / HTTP/1.1\r\nContent-Length: 5\r\nContent-Length: 6\r\n\r\nhello!");
      ("bad chunk size", "POST / HTTP/1.1\r\nTransfer-Encoding: chunked\r\n\r\nZZ\r\nabc\r\n0\r\n\r\n");
      ("missing colon", "GET / HTTP/1.1\r\nBadHeader\r\n\r\n") ]
  in
  List.iter
    (fun (name, wire) ->
      let buf = Bytes.of_string wire in
      let parser = Request_parser.create () in
      match Request_parser.feed parser ~buf ~off:0 ~len:(Bytes.length buf) with
      | (Request_parser.Request _, _) -> Printf.printf "%s: UNEXPECTED OK\n" name
      | (Request_parser.Need_more_bytes _, _) -> Printf.printf "%s: need_more\n" name
      | (Request_parser.Error e, _) -> Printf.printf "%s: %s\n" name (Error.to_debug_string e))
    cases;
  [%expect
    {|
    bare LF: Malformed_request { message = "bare LF in request line" }
    bad method: Malformed_request { message = "invalid method token" }
    CL+TE conflict: Malformed_request { message = "conflicting transfer-encoding and content-length" }
    dup CL: Malformed_request { message = "conflicting content-length" }
    bad chunk size: Malformed_request { message = "bad chunk size" }
    missing colon: Malformed_request { message = "header line missing colon" }
    |}]

let%expect_test "serialize response" =
  let headers = match Headers.of_list [ ("Content-Type", "text/plain"); ("X-Id", "7") ] with
    | Ok h -> h
    | Error _ -> Headers.empty
  in
  let resp = Response.make ~version:Version.Http11 Status.ok headers (Body.of_bytes "hello") in
  (match Response_serializer.serialize resp with
   | Ok bytes ->
     let s = Bytes.to_string bytes in
     let lines = List.map (fun l -> if String.length l > 0 && l.[String.length l - 1] = '\r' then String.sub l 0 (String.length l - 1) else l) (String.split_on_char '\n' s) in
     Printf.printf "%s\n" (String.concat "\\n" lines)
   | Error e -> Printf.printf "error: %s\n" (Error.to_debug_string e));
  [%expect
    {| HTTP/1.1 200 OK\nContent-Type: text/plain\nX-Id: 7\ncontent-length: 5\n\nhello |}]

let%expect_test "serialize_into respects slice bounds" =
  let resp = Response.make Status.created Headers.empty (Body.of_bytes "xy") in
  let buf = Bytes.create 64 in
  (match Response_serializer.serialize_into resp ~buf ~off:4 ~len:60 with
   | Ok n ->
     Printf.printf "wrote=%d head=%S\n" n (Bytes.sub_string buf 4 (min n 20))
   | Error e -> Printf.printf "error: %s\n" (Error.to_debug_string e));
  [%expect
    {| wrote=45 head="HTTP/1.1 201 Created" |}]

(* ---------- QCheck generators ---------- *)

let token_chars = "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789-._~"
let gen_natural = QCheck.map (fun i -> i land max_int) QCheck.int
let gen_tc = QCheck.map (fun i -> token_chars.[i mod String.length token_chars]) gen_natural

let gen_token =
  QCheck.map
    (fun (c, cs) -> String.make 1 c ^ String.concat "" (List.map (fun x -> String.make 1 x) cs))
    (QCheck.pair gen_tc (QCheck.list gen_tc))

let methods = [ Method.Get; Method.Post; Method.Put; Method.Delete; Method.Patch ]
let gen_method = QCheck.map (fun i -> List.nth methods (i mod List.length methods)) gen_natural

let gen_version = QCheck.map (fun b -> if b then Version.Http11 else Version.Http10) QCheck.bool

let gen_path =
  QCheck.map (fun segs -> "/" ^ String.concat "/" segs) (QCheck.list gen_token)

let gen_query = QCheck.map (fun b -> if b then "" else "?q=1") QCheck.bool

let header_names = [ "host"; "user-agent"; "accept"; "x-request-id"; "x-forwarded-for" ]
let gen_hname = QCheck.map (fun i -> List.nth header_names (i mod List.length header_names)) gen_natural

let dedupe_names pairs =
  let seen = Hashtbl.create 8 in
  List.filter
    (fun (n, _) -> if Hashtbl.mem seen n then false else (Hashtbl.add seen n (); true))
    pairs

let gen_headers =
  QCheck.map
    dedupe_names
    (QCheck.list (QCheck.pair gen_hname gen_token))

let encode_chunked body nchunks trailer =
  let len = String.length body in
  let base = len / nchunks and rem = len mod nchunks in
  let rec chunks i pos acc =
    if i >= nchunks || pos >= len then List.rev acc
    else begin
      let n = min (base + if i < rem then 1 else 0) (len - pos) in
      if n <= 0 then List.rev acc
      else begin
        let part = String.sub body pos n in
        chunks (i + 1) (pos + n) ((Printf.sprintf "%x\r\n%s\r\n" n part) :: acc)
      end
    end
  in
  let body_part = String.concat "" (chunks 0 0 []) in
  let trailer_part = if trailer then "x-trailer: done\r\n" else "" in
  body_part ^ "0\r\n" ^ trailer_part ^ "\r\n"

let build_request m path query version headers body mode nchunks trailer =
  let request_line =
    Method.to_string m ^ " " ^ path ^ query ^ " " ^ Version.to_string version
  in
  let framing =
    if mode = 0 then [ ("content-length", string_of_int (String.length body)) ]
    else [ ("transfer-encoding", "chunked") ]
  in
  let all_headers = List.rev_append framing headers in
  let head =
    String.concat "\r\n" (request_line :: List.map (fun (n, v) -> n ^ ": " ^ v) all_headers)
    ^ "\r\n\r\n"
  in
  let body_wire = if mode = 0 then body else encode_chunked body nchunks trailer in
  head ^ body_wire

let gen_request =
  let gen_head =
    QCheck.map
      (fun (((m, p), q), (v, h)) -> (m, p, q, v, h))
      (QCheck.pair
         (QCheck.pair (QCheck.pair gen_method gen_path) gen_query)
         (QCheck.pair gen_version gen_headers))
  in
  let gen_body =
    QCheck.map
      (fun ((body, mode), (nchunks, trailer)) -> (body, mode, nchunks, trailer))
      (QCheck.pair
         (QCheck.pair gen_token (QCheck.int_range 0 1))
         (QCheck.pair (QCheck.int_range 1 3) QCheck.bool))
  in
  QCheck.map
    (fun ((m, p, q, v, h), (body, mode, nchunks, trailer)) ->
      (build_request m p q v h body mode nchunks trailer, body))
    (QCheck.pair gen_head gen_body)

(* ---------- strong QCheck conjunctions ---------- *)

let%expect_test "chunk-split invariance for Content-Length and chunked" =
  QCheck.Test.check_exn
    (QCheck.Test.make ~name:"chunk-split invariance"
       (QCheck.pair gen_request (QCheck.list (QCheck.int_range 1 9)))
       (fun ((wire, _body), sizes) ->
         let buf = Bytes.of_string wire in
         let whole = run_request buf in
         let split = run_request ~sizes buf in
         same_outcome whole split));
  [%expect {| |}]

(* Deterministic CR/LF boundary coverage: every 1-byte and 2-byte chunk
   split must produce the identical Ok / Need_more / Error outcome as the
   single-slice feed, including a lone trailing '\r' that resolves '\r\n'
   vs. bare '\r' only on the next feed. *)
(* Non-destructive outcome signature: [same_outcome] takes the request
   body, so it cannot be reused across comparisons of one parsed value. *)
(* Error kind only: a split feed can diagnose a bare '\\r' one byte
earlier than the single-slice parse ("bare CR" vs. the downstream
"malformed request line"), so messages legitimately differ while the
outcome class must not. *)
let outcome_sig = function
  | ORequest r ->
    "R:" ^ Ax_types.Request.to_debug_string r
    ^ "|" ^ Ax_types.Body.contents (Ax_types.Request.body r)
  | OError e -> "E:" ^ Ax_types.Error.kind e
  | OIncomplete -> "I"

let%expect_test "CR/LF split-boundary invariance" =
  let wires =
    [ "GET /users/42?id=1 HTTP/1.1\r\nHost: example.com\r\nAccept: text/html\r\n\r\n";
      "POST /submit HTTP/1.1\r\nHost: x\r\nContent-Length: 5\r\n\r\nhello";
      "GET / HTTP/1.1\r\nBad: v\rX\r\n\r\n";
      "GET / HTTP/1.1\nHost: x\n\n";
      "GET /a\rX HTTP/1.1\r\n\r\n";
      "GET / HTTP/1.1\r\nHost: x\r\n\r" ]
  in
  List.iteri
    (fun wi wire ->
      let buf = Bytes.of_string wire in
      let len = Bytes.length buf in
      let whole = outcome_sig (run_request buf) in
      for p = 1 to len - 1 do
        let sp = outcome_sig (run_request ~sizes:[ p; len - p ] buf) in
        if sp <> whole then
          Printf.printf "DIVERGE wire=%d p=%d whole=%s split=%s\n" wi p whole sp;
        assert (sp = whole)
      done;
      assert
        (outcome_sig (run_request ~sizes:(List.init len (fun _ -> 1)) buf)
         = whole);
      assert
        (outcome_sig
           (run_request ~sizes:(List.init ((len + 1) / 2) (fun _ -> 2)) buf)
         = whole);
      print_endline (String.sub whole 0 (min 2 (String.length whole))))
    wires;
  [%expect {|
    R:
    R:
    E:
    E:
    E:
    I
    |}]

let resp_names = [ "content-type"; "x-id"; "cache-control"; "etag"; "x-frame" ]
let gen_rname = QCheck.map (fun i -> List.nth resp_names (i mod List.length resp_names)) gen_natural

let gen_resp_headers =
  QCheck.map
    dedupe_names
    (QCheck.list (QCheck.pair gen_rname gen_token))

let gen_status =
  QCheck.map
    (fun i -> match Status.of_int (100 + (i mod 500)) with Some s -> s | None -> Status.ok)
    gen_natural

let gen_response =
  QCheck.map
    (fun (((s, v), h), b) ->
      let headers = match Headers.of_list h with Ok hd -> hd | Error _ -> Headers.empty in
      (Response.make ~version:v s headers (Body.of_bytes b), b))
    (QCheck.pair
       (QCheck.pair (QCheck.pair gen_status gen_version) gen_resp_headers)
       gen_token)

let split_head_body s =
  let n = String.length s in
  let rec find i =
    if i + 4 > n then None
    else if String.sub s i 4 = "\r\n\r\n" then Some i
    else find (i + 1)
  in
  match find 0 with
  | Some i -> Some (String.sub s 0 i, String.sub s (i + 4) (n - i - 4))
  | None -> None

let response_wire_ok (resp, body_str) =
  match Response_serializer.serialize resp with
  | Error _ -> false
  | Ok bytes ->
    let s = Bytes.to_string bytes in
    match split_head_body s with
    | Some (head, bodywire) ->
      let lines = String.split_on_char '\n' head in
      let rec lines_ok = function
        | [] -> true
        | [ l ] -> not (String.contains l '\r')
        | l :: rest -> (String.length l > 0 && l.[String.length l - 1] = '\r') && lines_ok rest
      in
      let status_line =
        match lines with
        | l :: _ ->
          let l = if String.length l > 0 && l.[String.length l - 1] = '\r' then String.sub l 0 (String.length l - 1) else l in
          String.length l >= 12 && String.sub l 0 5 = "HTTP/" && l.[8] = ' '
          && String.for_all (fun c -> c >= '0' && c <= '9') (String.sub l 9 3)
        | [] -> false
      in
      String.length bodywire = String.length body_str
      && lines_ok lines
      && status_line
      && (let code = Status.code (Response.status resp) in
          (* Response_serializer suppresses Content-Length on 1xx/204/304
             (status_allows_body); the property must mirror that policy. *)
          let cl_expected =
            not ((code >= 100 && code < 200) || code = 204 || code = 304)
          in
          if cl_expected
          then
            contains_sub head
              ("content-length: " ^ string_of_int (String.length body_str))
          else not (contains_sub head "content-length: "))
    | None -> false

let%expect_test "response serialization structure round-trip" =
  QCheck.Test.check_exn
    (QCheck.Test.make ~name:"response wire structure" gen_response response_wire_ok);
  [%expect {| |}]

let tiny_limits : Limits.t =
  { max_request_line_bytes = 8;
    max_header_count = 1;
    max_header_bytes = 8;
    max_body_bytes = 4 }

let body_limited : Limits.t =
  { max_request_line_bytes = 8192;
    max_header_count = 128;
    max_header_bytes = 16384;
    max_body_bytes = 4 }

let header_limited : Limits.t =
  { max_request_line_bytes = 8192;
    max_header_count = 128;
    max_header_bytes = 16;
    max_body_bytes = 1048576 }

let bad_fixed =
  [ "GET / HTTP/1.1\nHost: x\n\n";
    "POST / HTTP/1.1\r\nContent-Length: 5\r\nTransfer-Encoding: chunked\r\n\r\n0\r\n\r\n";
    "POST /a HTTP/1.1\r\nContent-Length: 5\r\nContent-Length: 6\r\n\r\nhello!";
    "G@T / HTTP/1.1\r\n\r\n";
    "POST / HTTP/1.1\r\nTransfer-Encoding: chunked\r\n\r\n5\r\nabc" ]

let gen_bad =
  QCheck.map
    (fun (i, t) ->
      match i mod 9 with
      | 5 -> ("GET / HTTP/1.1\r\nHost: example.com\r\n\r\n", Some tiny_limits)
      | 6 -> (t ^ " / HTTP/1.1\n\n", None)
      | 7 -> ("POST / HTTP/1.1\r\nContent-Length: 10\r\n\r\n0123456789", Some body_limited)
      | 8 -> ("GET / HTTP/1.1\r\nX-Big: abcdefghijklmnopqrstuvwxyz\r\n\r\n", Some header_limited)
      | k -> (List.nth bad_fixed k, None))
    (QCheck.pair gen_natural gen_token)

let%expect_test "adversarial negatives never produce a request" =
  QCheck.Test.check_exn
    (QCheck.Test.make ~name:"adversarial negatives" gen_bad
       (fun (wire, limits) ->
         let buf = Bytes.of_string wire in
         (match run_request ?limits buf with
          | ORequest _ -> false
          | OError _ | OIncomplete -> true)));
  [%expect {| |}]

(* ---------- zero-allocation hot path (OxCaml) ---------- *)

(* [Gc.quick_stat] allocates its own stats record (~24 words) after sampling
   [minor_words], so every raw delta carries that constant phantom offset.
   [alloc_delta] brackets the call with a second null measurement and
   subtracts it, yielding the true allocation of [f]. *)
let alloc_delta f =
  let a = (Gc.quick_stat ()).Gc.minor_words in
  f ();
  let b = (Gc.quick_stat ()).Gc.minor_words in
  let c = (Gc.quick_stat ()).Gc.minor_words in
  let d = (Gc.quick_stat ()).Gc.minor_words in
  int_of_float (b -. a) - int_of_float (d -. c)

let%expect_test "zero-alloc hot path" =
  let wire =
    "GET /users/42?id=1 HTTP/1.1\r\nHost: example.com\r\nAccept: text/html\r\n\r\n"
  in
  let buf = Bytes.of_string wire in
  (* warmup: parser/serializer first-call caches *)
  let p0 = Request_parser.create () in
  ignore (fst (Request_parser.feed p0 ~buf ~off:0 ~len:(Bytes.length buf)));
  let headers =
    match Headers.of_list [ ("Content-Type", "text/plain"); ("X-Id", "7") ] with
    | Ok h -> h
    | Error _ -> Headers.empty
  in
  let resp0 =
    Response.make ~version:Version.Http11 Status.ok headers (Body.of_bytes "hello")
  in
  let obuf0 = Bytes.create 256 in
  ignore (Response_serializer.serialize_into resp0 ~buf:obuf0 ~off:0 ~len:256);

  let parser = Request_parser.create () in
  let feed_out =
    ref (Request_parser.Error (Ax_types.Error.Internal { message = "unrun" }), 0)
  in
  let feed_words =
    alloc_delta (fun () ->
        feed_out := Request_parser.feed parser ~buf ~off:0 ~len:(Bytes.length buf))
  in
  Printf.printf "feed.minor_words=%d\n" feed_words;

  let res, _ = !feed_out in
  let req =
    match res with
    | Request_parser.Request (r, _) -> r
    | _ -> failwith "expected complete request"
  in
  let hdrs = Request.headers req in

  let mem_hit = alloc_delta (fun () -> assert (Headers.mem hdrs "host")) in
  let mem_miss = alloc_delta (fun () -> assert (not (Headers.mem hdrs "x-missing"))) in
  Printf.printf "headers.mem_hit.minor_words=%d headers.mem_miss.minor_words=%d\n"
    mem_hit mem_miss;
  assert (mem_hit = 0 && mem_miss = 0);

  let path_words, path =
    let p = ref "" in
    let w =
      alloc_delta (fun () -> p := Request.Target.path (Request.target req))
    in
    (w, !p)
  in
  Printf.printf "target.path.minor_words=%d path=%s\n" path_words path;

  let resp =
    Response.make ~version:Version.Http11 Status.ok headers (Body.of_bytes "hello")
  in
  let obuf = Bytes.create 256 in
  let ser_words, ser_res =
    let r = ref (Error (Ax_types.Error.Internal { message = "unrun" })) in
    let w =
      alloc_delta (fun () ->
          r := Response_serializer.serialize_into resp ~buf:obuf ~off:0 ~len:256)
    in
    (w, !r)
  in
  (match ser_res with
   | Ok n ->
     Printf.printf "serialize_into.minor_words=%d wrote=%d\n" ser_words n
   | Error _ -> print_endline "serialize_into error");
  [%expect {|
    feed.minor_words=95
    headers.mem_hit.minor_words=0 headers.mem_miss.minor_words=0
    target.path.minor_words=3 path=/users/42
    serialize_into.minor_words=4 wrote=78
    |}]

(* ---------- serialize / serialize_into byte parity ---------- *)

(* [Body.t] is consumable, so each case builds two independent responses;
   parity is judged on identical wire bytes (or identical errors for
   stream bodies, which [prepare] rejects before framing). *)
let parity_case name mk =
  let r1 = mk () in
  let r2 = mk () in
  let r3 = mk () in
  let buf = Bytes.create 65536 in
  (* [serialized_size] is non-consuming: safe to call on a third
     independent response before either serializer runs. *)
  let size = Response_serializer.serialized_size r3 in
  let s1 = Response_serializer.serialize r1 in
  let size_note =
    match s1 with
    | Error _ -> if size = -1 then "size-na" else "SIZE-MISMATCH"
    | Ok b1 -> if size = Bytes.length b1 then "size-ok" else "SIZE-MISMATCH"
  in
  match s1 with
  | Error e1 ->
    (match Response_serializer.serialize_into r2 ~buf ~off:0 ~len:(Bytes.length buf) with
     | Error e2 ->
       Printf.printf
         "%s: %s %s\n"
         name
         (if Error.to_debug_string e1 = Error.to_debug_string e2
          then "error-parity"
          else "MISMATCH")
         size_note
     | Ok _ -> Printf.printf "%s: MISMATCH %s\n" name size_note)
  | Ok b1 ->
    (match Response_serializer.serialize_into r2 ~buf ~off:0 ~len:(Bytes.length buf) with
     | Error _ -> Printf.printf "%s: MISMATCH %s\n" name size_note
     | Ok n ->
       let w2 = Bytes.sub_string buf 0 n in
       Printf.printf
         "%s: %s %s\n"
         name
         (if String.equal (Bytes.to_string b1) w2 then "byte-parity" else "MISMATCH")
         size_note)
;;

let%expect_test "serialize and serialize_into emit identical wire bytes" =
  parity_case "200-fixed" (fun () ->
    Response.make Status.ok Headers.empty (Body.of_string "hello"));
  parity_case "200-empty" (fun () -> Response.text "");
  parity_case "200-of-seq" (fun () ->
    Response.make
      Status.ok
      Headers.empty
      (Body.of_seq (List.to_seq [ "chunk1"; "chunk2" ])));
  parity_case "200-of-stream" (fun () ->
    let rest = ref [ "a"; "b" ] in
    Response.make
      Status.ok
      Headers.empty
      (Body.of_stream (fun () ->
         match !rest with
         | [] -> None
         | h :: t ->
           rest := t;
           Some h)));
  parity_case "204" (fun () ->
    Response.make Status.no_content Headers.empty (Body.of_string ""));
  parity_case "304-etag" (fun () ->
    let s304 =
      match Status.of_int 304 with
      | Some s -> s
      | None -> assert false
    in
    Response.make s304 (Headers.of_list_exn [ "etag", "\"v1\"" ]) (Body.of_string ""));
  parity_case "101-upgrade" (fun () ->
    let s101 =
      match Status.of_int 101 with
      | Some s -> s
      | None -> assert false
    in
    Response.make
      s101
      (Headers.of_list_exn [ "upgrade", "websocket"; "connection", "Upgrade" ])
      (Body.of_string ""));
  parity_case "302-location" (fun () -> Response.redirect "/next");
  [%expect
    {|
    200-fixed: byte-parity size-ok
    200-empty: byte-parity size-ok
    200-of-seq: error-parity size-na
    200-of-stream: error-parity size-na
    204: byte-parity size-ok
    304-etag: byte-parity size-ok
    101-upgrade: byte-parity size-ok
    302-location: byte-parity size-ok
    |}]
;;

(* [serialize_into]'s size check runs before the body is taken, so an
   undersized buffer must leave the response serializable via [serialize]. *)
let%expect_test "serialize_into undersized buffer does not consume body" =
  let resp = Response.text "retry-me" in
  let tiny = Bytes.create 4 in
  (match Response_serializer.serialize_into resp ~buf:tiny ~off:0 ~len:4 with
   | Error _ -> ()
   | Ok _ -> print_endline "unexpected fit");
  (match Response_serializer.serialize resp with
   | Ok b -> Printf.printf "recovered=%d\n" (Bytes.length b)
   | Error _ -> print_endline "MISMATCH");
  [%expect {| recovered=87 |}]
;;

 let tiny_limits : Limits.t =
   { max_request_line_bytes = 8
   ; max_header_count = 1
   ; max_header_bytes = 8
   ; max_body_bytes = 4
   }
 ;;
 
 let body_limited : Limits.t =
   { max_request_line_bytes = 8192
   ; max_header_count = 128
   ; max_header_bytes = 16384
   ; max_body_bytes = 4
   }
 ;;
 
 let header_limited : Limits.t =
   { max_request_line_bytes = 8192
   ; max_header_count = 128
   ; max_header_bytes = 16
   ; max_body_bytes = 1048576
   }
 ;;
 
 let bad_fixed =
   [ "GET / HTTP/1.1\nHost: x\n\n"
   ; "POST / HTTP/1.1\r\nContent-Length: 5\r\nTransfer-Encoding: chunked\r\n\r\n0\r\n\r\n"
   ; "POST /a HTTP/1.1\r\nContent-Length: 5\r\nContent-Length: 6\r\n\r\nhello!"
   ; "G@T / HTTP/1.1\r\n\r\n"
   ; "POST / HTTP/1.1\r\nTransfer-Encoding: chunked\r\n\r\n5\r\nabc"
   ]
 ;;
 
 let gen_bad =
   QCheck.map
     (fun (i, t) ->
        match i mod 9 with
        | 5 -> "GET / HTTP/1.1\r\nHost: example.com\r\n\r\n", Some tiny_limits
        | 6 -> t ^ " / HTTP/1.1\n\n", None
        | 7 -> "POST / HTTP/1.1\r\nContent-Length: 10\r\n\r\n0123456789", Some body_limited
        | 8 ->
          ( "GET / HTTP/1.1\r\nX-Big: abcdefghijklmnopqrstuvwxyz\r\n\r\n"
          , Some header_limited )
        | k -> List.nth bad_fixed k, None)
     (QCheck.pair gen_natural gen_token)
 ;;
 
 let%expect_test "adversarial negatives never produce a request" =
   QCheck.Test.check_exn
     (QCheck.Test.make ~name:"adversarial negatives" gen_bad (fun (wire, limits) ->
        let buf = Bytes.of_string wire in
        match run_request ?limits buf with
        | ORequest _ -> false
        | OError _ | OIncomplete -> true));
   [%expect {| |}]
 ;;
 
 (* ---------- zero-allocation hot path (OxCaml) ---------- *)
 
 (* [Gc.quick_stat] allocates its own stats record (~24 words) after sampling
    [minor_words], so every raw delta carries that constant phantom offset.
    [alloc_delta] brackets the call with a second null measurement and
    subtracts it, yielding the true allocation of [f]. *)
 let alloc_delta f =
   let a = (Gc.quick_stat ()).Gc.minor_words in
   f ();
   let b = (Gc.quick_stat ()).Gc.minor_words in
   let c = (Gc.quick_stat ()).Gc.minor_words in
   let d = (Gc.quick_stat ()).Gc.minor_words in
   int_of_float (b -. a) - int_of_float (d -. c)
 ;;
 
 let%expect_test "zero-alloc hot path" =
   let wire =
     "GET /users/42?id=1 HTTP/1.1\r\nHost: example.com\r\nAccept: text/html\r\n\r\n"
   in
   let buf = Bytes.of_string wire in
   (* warmup: parser/serializer first-call caches *)
   let p0 = Request_parser.create () in
   ignore (fst (Request_parser.feed p0 ~buf ~off:0 ~len:(Bytes.length buf)));
   let headers =
     match Headers.of_list [ "Content-Type", "text/plain"; "X-Id", "7" ] with
     | Ok h -> h
     | Error _ -> Headers.empty
   in
   let resp0 =
     Response.make ~version:Version.Http11 Status.ok headers (Body.of_string "hello")
   in
   let obuf0 = Bytes.create 256 in
   ignore (Response_serializer.serialize_into resp0 ~buf:obuf0 ~off:0 ~len:256);
   let parser = Request_parser.create () in
   let feed_out =
     ref (Request_parser.Error (Ax_types.Error.Internal { message = "unrun" }), 0)
   in
   let feed_words =
     alloc_delta (fun () ->
       feed_out := Request_parser.feed parser ~buf ~off:0 ~len:(Bytes.length buf))
   in
   Printf.printf "feed.minor_words=%d\n" feed_words;
   let res, _ = !feed_out in
   let req =
     match res with
     | Request_parser.Request (r, _) -> r
     | _ -> failwith "expected complete request"
   in
   let hdrs = Request.headers req in
   let mem_hit = alloc_delta (fun () -> assert (Headers.mem hdrs "host")) in
   let mem_miss = alloc_delta (fun () -> assert (not (Headers.mem hdrs "x-missing"))) in
   Printf.printf
     "headers.mem_hit.minor_words=%d headers.mem_miss.minor_words=%d\n"
     mem_hit
     mem_miss;
   assert (mem_hit = 0 && mem_miss = 0);
   let path_words, path =
     let p = ref "" in
     let w = alloc_delta (fun () -> p := Request.Target.path (Request.target req)) in
     w, !p
   in
   Printf.printf "target.path.minor_words=%d path=%s\n" path_words path;
   let resp =
     Response.make ~version:Version.Http11 Status.ok headers (Body.of_string "hello")
   in
   let obuf = Bytes.create 256 in
   let ser_words, ser_res =
     let r = ref (Error (Ax_types.Error.Internal { message = "unrun" })) in
     let w =
       alloc_delta (fun () ->
         r := Response_serializer.serialize_into resp ~buf:obuf ~off:0 ~len:256)
     in
     w, !r
   in
   (match ser_res with
    | Ok n -> Printf.printf "serialize_into.minor_words=%d wrote=%d\n" ser_words n
    | Error _ -> print_endline "serialize_into error");
   [%expect
     {|
     feed.minor_words=95
     headers.mem_hit.minor_words=0 headers.mem_miss.minor_words=0
     target.path.minor_words=3 path=/users/42
     serialize_into.minor_words=4 wrote=78
     |}]
 ;;
 
(* ---------- chunked streaming ---------- *)

let%expect_test "encode_chunk framing invariants" =
  Printf.printf "empty=%S\n" (Response_serializer.encode_chunk "");
  Printf.printf "abc=%S\n" (Response_serializer.encode_chunk "abc");
  Printf.printf "final=%S\n" Response_serializer.final_chunk;
  let big = String.make 40000 'x' in
  let enc = Response_serializer.encode_chunk big in
  Printf.printf "big_len=%d hex_prefix=%S\n"
    (String.length enc)
    (String.sub enc 0 (String.index enc '\r'));
  [%expect {|
    empty=""
    abc="3\r\nabc\r\n"
    final="0\r\n\r\n"
    big_len=40008 hex_prefix="9c40"
    |}]

let%expect_test "serialize_stream_headers http11 vs http10 vs no-body status" =
  let mk_resp version status headers =
    Response.make ~version status headers (Body.of_stream (fun () -> None))
  in
  let h11 =
    mk_resp Version.Http11 Status.ok
      (Headers.of_list_exn
         [ ("content-type", "text/plain"); ("content-length", "999") ])
  in
  let (head11, mode11) = Response_serializer.serialize_stream_headers h11 in
  Printf.printf "h11 mode=%s head=%S\n"
    (match mode11 with `Chunked -> "Chunked" | `Close_delimited -> "Close")
    (String.concat "\n" (List.map (fun l -> if String.length l > 0 && l.[String.length l - 1] = '\r' then String.sub l 0 (String.length l - 1) else l) (String.split_on_char '\n' head11)));
  let h10 = mk_resp Version.Http10 Status.ok Headers.empty in
  let (head10, mode10) = Response_serializer.serialize_stream_headers h10 in
  Printf.printf "h10 mode=%s te=%b cl=%b connclose=%b\n"
    (match mode10 with `Chunked -> "Chunked" | `Close_delimited -> "Close")
    (contains_sub head10 "transfer-encoding")
    (contains_sub head10 "content-length")
    (contains_sub head10 "connection: close");
  let n204 = mk_resp Version.Http11 Status.no_content Headers.empty in
  let (head204, _) = Response_serializer.serialize_stream_headers n204 in
  Printf.printf "204=%S\n"
    (String.sub head204 0 (String.index head204 '\r'));
  [%expect {|
    h11 mode=Chunked head="HTTP/1.1 200 OK\ntransfer-encoding: chunked\ncontent-type: text/plain\n\n"
    h10 mode=Close te=false cl=false connclose=true
    204="HTTP/1.1 204 No Content"
    |}]

let%expect_test "fixed body with explicit Transfer-Encoding: chunked is framed" =
  let resp =
    Response.make ~version:Version.Http11 Status.ok
      (Headers.of_list_exn [ ("transfer-encoding", "chunked") ])
      (Body.of_string "hi")
  in
  (match Response_serializer.serialize resp with
   | Ok bytes ->
     let s = Bytes.to_string bytes in
     Printf.printf "tail=%S framed=%b\n"
       (String.sub s (String.length s - 9) 9)
       (contains_sub s "2\r\nhi\r\n0\r\n\r\n")
   | Error e -> Printf.printf "error: %s\n" (Error.to_debug_string e));
  [%expect {| tail="hi\r\n0\r\n\r\n" framed=true |}]
