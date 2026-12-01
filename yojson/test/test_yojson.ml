open Ax_core
open Ax_types

let body_ctx s =
  let req =
    Request.make
      Method.Post
      (Request.Target.make "/")
      Version.Http11
      Headers.empty
      (Body.of_string s)
  in
  Context.create req Ax_router.Params.empty
;;

let err_str = function
  | Ax_extract.Extractor.Missing_field { source; name } ->
    Printf.sprintf "Missing_field(%s,%s)" source name
  | Ax_extract.Extractor.Invalid_format { source; name; expected; raw } ->
    Printf.sprintf "Invalid_format(%s,%s,%s,%S)" source name expected raw
  | Ax_extract.Extractor.Body_too_large { max_bytes; actual_bytes } ->
    Printf.sprintf "Body_too_large(%d>%d)" actual_bytes max_bytes
  | Ax_extract.Extractor.Malformed_json m -> Printf.sprintf "Malformed_json(%S)" m
  | Ax_extract.Extractor.Body_consumed { source } ->
    Printf.sprintf "Body_consumed(%s)" source
;;

let show f r =
  match r with
  | Ok v -> Printf.sprintf "Ok(%s)" (f v)
  | Error e -> Printf.sprintf "Error(%s)" (err_str e)
;;

let decode_name = function
  | `Assoc [ ("name", `String s) ] -> Ok s
  | _ -> Error "expected {\"name\": string}"
;;

let%expect_test "ax_yojson body: valid, malformed, schema-mismatch, oversized" =
  print_endline
    (Printf.sprintf
       "%s\n%s\n%s\n%s"
       (show (fun s -> s) (Ax_yojson.body decode_name (body_ctx {|{"name":"ax"}|})))
       (show (fun s -> s) (Ax_yojson.body decode_name (body_ctx {|{"name":|})))
       (show (fun s -> s) (Ax_yojson.body decode_name (body_ctx {|{"name":42}|})))
       (show
          (fun s -> s)
          (Ax_yojson.body ~max_bytes:4 decode_name (body_ctx {|{"name":"toolong"}|}))));
  [%expect
    {|
    Ok(ax)
    Error(Malformed_json("Line 1, bytes 7-8:\nUnexpected end of input"))
    Error(Invalid_format(json,body,decoder accepted value (expected {"name": string}),"{\"name\":42}"))
    Error(Body_too_large(18>4))
    |}]
;;

let%expect_test "ax_yojson json response builder" =
  let resp = Ax_yojson.json (`Assoc [ "ok", `Bool true ]) in
  let body =
    match Body.take (Response.body resp) with
    | Some s -> s
    | None -> "<consumed>"
  in
  print_endline
    (Printf.sprintf
       "status=%d ct=%s body=%s"
       (Status.code (Response.status resp))
       (match Headers.get (Response.headers resp) "content-type" with
        | Some v -> v
        | None -> "<none>")
       body);
  [%expect {| status=200 ct=application/json; charset=utf-8 body={"ok":true} |}]
;;

(* ---------- QCheck ---------- *)

let gen_string =
  QCheck.map
    (fun i ->
       String.init ((i land 7) + 1) (fun j -> "abcxyz019 _-".[(i lsr (j + 1)) land 11]))
    (QCheck.map (fun i -> i land max_int) QCheck.int)
;;

let take n l =
  let rec go n acc l =
    if n <= 0
    then List.rev acc
    else (
      match l with
      | [] -> List.rev acc
      | x :: t -> go (n - 1) (x :: acc) t)
  in
  go n [] l
;;

let rec gen_json depth =
  if depth <= 0
  then
    QCheck.oneof
      [ QCheck.map
          (fun i -> `Int (i land 0xFFFF))
          (QCheck.map (fun i -> i land max_int) QCheck.int)
      ; QCheck.map (fun s -> `String s) gen_string
      ; QCheck.map (fun b -> `Bool b) QCheck.bool
      ]
  else
    QCheck.oneof_weighted
      [ ( 1
        , QCheck.map
            (fun i -> `Int (i land 0xFFFF))
            (QCheck.map (fun i -> i land max_int) QCheck.int) )
      ; 2, QCheck.map (fun s -> `String s) gen_string
      ; 1, QCheck.map (fun b -> `Bool b) QCheck.bool
      ; ( 1
        , QCheck.map
            (fun l -> `List (take 4 l))
            (QCheck.list_size (QCheck.Gen.int_range 0 4) (gen_json (depth - 1))) )
      ; ( 1
        , QCheck.map
            (fun l ->
               `Assoc (List.mapi (fun i j -> Printf.sprintf "k%d" i, j) (take 4 l)))
            (QCheck.list_size (QCheck.Gen.int_range 0 4) (gen_json (depth - 1))) )
      ]
;;

let check_roundtrip v =
  let resp = Ax_yojson.json v in
  let s =
    match Body.take (Response.body resp) with
    | Some s -> s
    | None -> assert false
  in
  let ctx = body_ctx s in
  (match Ax_yojson.body (fun j -> Ok j) ctx with
   | Ok v' -> assert (Yojson.Safe.to_string v' = Yojson.Safe.to_string v)
   | Error e -> assert false);
  true
;;

let%expect_test "json -> body round-trip property" =
  QCheck.Test.check_exn
    (QCheck.Test.make ~name:"json round-trip" (gen_json 3) check_roundtrip);
  [%expect {| |}]
;;
