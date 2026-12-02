open Ax_router
open Ax_types

let%expect_test _ =
  let router = Simple.create () in
  let add method_ pattern value =
    match Simple.add router method_ pattern value with
    | Ok _ -> ()
    | Error e -> failwith e
  in
  add Method.Get "/users/new" 1;
  add Method.Get "/users/:id" 2;
  add Method.Post "/users/:id" 3;
  add Method.Get "/files/*" 4;
  let show method_ path =
    match Simple.lookup router method_ path with
    | Simple.Match (value, params) ->
      Printf.sprintf "Match(%d, %s)" value (Params.to_debug_string params)
    | Simple.No_match -> "No_match"
    | Simple.Method_not_allowed methods ->
      "Method_not_allowed ["
      ^ String.concat ", " (List.map Method.to_string methods)
      ^ "]"
  in
  List.iter
    (fun path -> print_endline (path ^ " -> " ^ show Method.Get path))
    [ "/users/new"
    ; "/users/42"
    ; "/users/"
    ; "/users"
    ; "/files/a/b"
    ; "/missing"
    ; "/users/new/extra"
    ];
  print_endline ("POST /users/42 -> " ^ show Method.Post "/users/42");
  print_endline ("DELETE /users/42 -> " ^ show Method.Delete "/users/42");
  (match Path_pattern.compile "/a/:x/:y" with
   | Ok pattern ->
     print_endline (Path_pattern.to_debug_string pattern);
     (match Path_pattern.match_path pattern "/a/1/2" with
      | Some params -> print_endline (Params.to_debug_string params)
      | None -> print_endline "no match")
   | Error e -> print_endline e);
  List.iter
    (fun pattern ->
       match Path_pattern.compile pattern with
       | Ok _ -> print_endline (pattern ^ " -> ok")
       | Error e -> print_endline (pattern ^ " -> " ^ e))
    [ "users"; "/:id/:id"; "/a/*/b"; "/ok"; "/*"; "/:bad-name!" ];
  [%expect
    {|
    /users/new -> Match(1, Params.of_list [])
    /users/42 -> Match(2, Params.of_list [("id", "42")])
    /users/ -> No_match
    /users -> No_match
    /files/a/b -> Match(4, Params.of_list [])
    /missing -> No_match
    /users/new/extra -> No_match
    POST /users/42 -> Match(3, Params.of_list [("id", "42")])
    DELETE /users/42 -> Method_not_allowed [GET, POST]
    /a/:x/:y
    Params.of_list [("x", "1"); ("y", "2")]
    users -> pattern must start with '/'
    /:id/:id -> duplicate parameter name "id"
    /a/*/b -> `*` wildcard must be the last segment
    /ok -> ok
    /* -> ok
    /:bad-name! -> invalid parameter name "bad-name!"
    |}]
;;

let%expect_test _ =
  (match Params.of_list [ "a", "1"; "b", "2" ] with
   | Ok params ->
     print_endline (Params.to_debug_string params);
     print_endline (string_of_bool (Params.get params "a" = Some "1"));
     print_endline (string_of_int (Params.length params));
     List.iter
       (fun (name, value) -> print_endline (name ^ "=" ^ value))
       (Params.to_list params)
   | Error e -> print_endline e);
  (match Params.of_list [ "a", "1"; "a", "2" ] with
   | Ok _ -> print_endline "dup accepted"
   | Error e -> print_endline ("dup -> " ^ e));
  let router = Simple.create () in
  let _ = Simple.add router Method.Get "/x" 1 in
  print_endline
    (match Simple.add router Method.Get "/x" 2 with
     | Ok _ -> "dup route accepted"
     | Error e -> "dup route -> " ^ e);
  [%expect
    {|
    Params.of_list [("a", "1"); ("b", "2")]
    true
    2
    a=1
    b=2
    dup -> duplicate parameter "a"
    dup route -> duplicate route
    |}]
;;

let token_chars = "abcXYZ019-._~"

let token_char =
  QCheck.map (fun i -> token_chars.[i]) (QCheck.int_bound (String.length token_chars - 1))
;;

let token_string =
  QCheck.map
    (fun cs ->
       match cs with
       | [] -> "x"
       | _ -> String.concat "" (List.map (fun c -> String.make 1 c) cs))
    (QCheck.list_size (QCheck.Gen.int_range 0 8) token_char)
;;

let gen_segment = QCheck.pair QCheck.bool token_string
let gen_extras = QCheck.list_size (QCheck.Gen.int_range 0 6) token_string

let gen_case =
  QCheck.map
    (fun ((elems, wild), extras) ->
       let idx = ref 0 in
       let pats = ref []
       and paths = ref []
       and binds = ref [] in
       List.iter
         (fun (is_param, s) ->
            if is_param
            then (
              let name = "p" ^ string_of_int !idx in
              incr idx;
              pats := (":" ^ name) :: !pats;
              paths := s :: !paths;
              binds := (name, s) :: !binds)
            else (
              pats := s :: !pats;
              paths := s :: !paths))
         elems;
       let pats = List.rev !pats
       and paths = List.rev !paths
       and binds = List.rev !binds in
       let pats, paths = if wild then pats @ [ "*" ], paths @ extras else pats, paths in
       "/" ^ String.concat "/" pats, "/" ^ String.concat "/" paths, binds)
    (QCheck.pair
       (QCheck.pair (QCheck.list_size (QCheck.Gen.int_range 0 6) gen_segment) QCheck.bool)
       gen_extras)
;;

let%expect_test _ =
  QCheck.Test.check_exn
    (QCheck.Test.make
       ~name:"pattern_path_roundtrip"
       gen_case
       (fun (pattern, path, binds) ->
          match Path_pattern.compile pattern with
          | Error _ -> false
          | Ok compiled ->
            (match Path_pattern.match_path compiled path with
             | None -> false
             | Some params -> Params.to_list params = binds)));
  [%expect {||}]
;;

let methods =
  [ Method.Get
  ; Method.Post
  ; Method.Put
  ; Method.Delete
  ; Method.Patch
  ; Method.Head
  ; Method.Options
  ; Method.Connect
  ; Method.Trace
  ]
;;

let gen_methods =
  QCheck.map
    (fun (i, j) ->
       let a = i mod 9 in
       List.nth methods a, List.nth methods ((a + 1 + j) mod 9))
    (QCheck.pair (QCheck.int_bound 8) (QCheck.int_bound 7))
;;

let%expect_test _ =
  QCheck.Test.check_exn
    (QCheck.Test.make ~name:"method_isolation" gen_methods (fun (m1, m2) ->
       let router = Simple.create () in
       match Simple.add router m1 "/iso" 1 with
       | Error _ -> false
       | Ok _ ->
         (match Simple.lookup router m2 "/iso" with
          | Simple.Match _ -> false
          | Simple.No_match -> false
          | Simple.Method_not_allowed allowed -> allowed = [ m1 ])));
  [%expect {||}]
;;

(* ---------- radix snapshot ---------- *)

let%expect_test "radix router lookup snapshot" =
  let router = Radix.create () in
  let add router method_ pattern value =
    match Radix.add router method_ pattern value with
    | Ok router -> router
    | Error e -> failwith e
  in
  let router = add router Method.Get "/users/new" 1 in
  let router = add router Method.Get "/users/:id" 2 in
  let router = add router Method.Post "/users/:id" 3 in
  let router = add router Method.Get "/files/*" 4 in
  let show method_ path =
    match Radix.lookup router method_ path with
    | Radix.Match (value, params) ->
      Printf.sprintf "Match(%d, %s)" value (Params.to_debug_string params)
    | Radix.No_match -> "No_match"
    | Radix.Method_not_allowed methods ->
      "Method_not_allowed ["
      ^ String.concat ", " (List.map Method.to_string methods)
      ^ "]"
  in
  List.iter
    (fun path -> print_endline (path ^ " -> " ^ show Method.Get path))
    [ "/users/new"
    ; "/users/42"
    ; "/users/"
    ; "/users"
    ; "/files/a/b"
    ; "/missing"
    ; "/users/new/extra"
    ; "/files"
    ];
  print_endline ("POST /users/42 -> " ^ show Method.Post "/users/42");
  print_endline ("DELETE /users/42 -> " ^ show Method.Delete "/users/42");
  [%expect
    {|
    /users/new -> Match(1, Params.of_list [])
    /users/42 -> Match(2, Params.of_list [("id", "42")])
    /users/ -> No_match
    /users -> No_match
    /files/a/b -> Match(4, Params.of_list [])
    /missing -> No_match
    /users/new/extra -> No_match
    /files -> Match(4, Params.of_list [])
    POST /users/42 -> Match(3, Params.of_list [("id", "42")])
    DELETE /users/42 -> Method_not_allowed [GET, POST]
    |}]
;;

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
  int_of_float ((b -. a -. (d -. c)) /. 8.)
;;

(* Steady-state allocation per lookup kind. Routes cover static, param,
   and wildcard branches plus a deep miss. *)
let%expect_test "radix lookup allocation by match kind" =
  let router = Radix.create () in
  let add r m p v =
    match Radix.add r m p v with
    | Ok r -> r
    | Error e -> failwith e
  in
  let router = add router Method.Get "/users/new" 1 in
  let router = add router Method.Get "/users/:id" 2 in
  let router = add router Method.Get "/files/*" 3 in
  let router = add router Method.Get "/a/b/c/d/e" 4 in
  let lookup_words path =
    alloc_delta (fun () -> ignore (Radix.lookup router Method.Get path))
  in
  (* warmup: first lookups pay one-time costs *)
  ignore (Radix.lookup router Method.Get "/users/new");
  ignore (Radix.lookup router Method.Get "/users/42");
  ignore (Radix.lookup router Method.Get "/files/a/b");
  ignore (Radix.lookup router Method.Get "/missing");
  let static_w = lookup_words "/users/new" in
  let param_w = lookup_words "/users/42" in
  let wild_w = lookup_words "/files/a/b/c" in
  let fail_w = lookup_words "/missing/deep/path" in
  Printf.printf
    "radix.lookup static=%d param=%d wild=%d fail=%d\n"
    static_w
    param_w
    wild_w
    fail_w;
  [%expect {| radix.lookup static=36 param=38 wild=16 fail=0 |}]
;;

(* ---------- oracle equivalence: Radix vs Simple ---------- *)

type oracle_outcome =
  | OM of int * (string * string) list
  | ONM
  | OMA of Method.t list

let simple_outcome = function
  | Simple.Match (v, p) -> OM (v, Params.to_list p)
  | Simple.No_match -> ONM
  | Simple.Method_not_allowed ms -> OMA ms
;;

let radix_outcome = function
  | Radix.Match (v, p) -> OM (v, Params.to_list p)
  | Radix.No_match -> ONM
  | Radix.Method_not_allowed ms -> OMA ms
;;

let pat_segs = [| "users"; "posts"; "new"; "42"; ":id"; ":org" |]
let path_segs = [| "users"; "posts"; "new"; "42"; "u7"; ""; "x" |]
let pick pool = QCheck.map (fun i -> pool.(i mod Array.length pool)) QCheck.nat

let gen_pattern_body =
  QCheck.map
    (fun segs -> "/" ^ String.concat "/" segs)
    (QCheck.list_size (QCheck.Gen.int_range 0 6) (pick pat_segs))
;;

let gen_route_pattern =
  QCheck.map
    (fun (body, wild) -> if wild then body ^ "/*" else body)
    (QCheck.pair gen_pattern_body QCheck.bool)
;;

let gen_route =
  QCheck.pair
    (QCheck.map (fun i -> List.nth methods (i mod 9)) (QCheck.int_bound 8))
    gen_route_pattern
;;

let gen_routes =
  QCheck.map
    (fun routes -> List.sort_uniq compare routes)
    (QCheck.list_size (QCheck.Gen.int_range 0 8) gen_route)
;;

let gen_query =
  QCheck.pair
    (QCheck.map (fun i -> List.nth methods (i mod 9)) (QCheck.int_bound 8))
    (QCheck.map
       (fun segs -> "/" ^ String.concat "/" segs)
       (QCheck.list_size (QCheck.Gen.int_range 0 6) (pick path_segs)))
;;

let gen_queries = QCheck.list_size (QCheck.Gen.int_range 0 25) gen_query

let%expect_test "radix_simple_oracle_equivalence" =
  QCheck.Test.check_exn
    (QCheck.Test.make
       ~name:"radix_simple_oracle"
       ~count:100
       (QCheck.pair gen_routes gen_queries)
       (fun (routes, queries) ->
          let rs = Simple.create ()
          and rr = Radix.create () in
          let rr =
            List.fold_left
              (fun rr (i, (m, pat)) ->
                 let sres = Simple.add rs m pat i in
                 let rres = Radix.add rr m pat i in
                 match sres, rres with
                 | Error a, Error b ->
                   assert (a = b);
                   rr
                 | Ok _, Ok r -> r
                 | _ -> assert false)
              rr
              (List.mapi (fun i x -> i, x) routes)
          in
          List.iter
            (fun (m, path) ->
               assert (
                 simple_outcome (Simple.lookup rs m path)
                 = radix_outcome (Radix.lookup rr m path)))
            queries;
          true));
  [%expect {||}]
;;

let%expect_test "radix router plugs into core app" =
  let app = Ax_core.App.create () in
  let app =
    Ax_core.App.get
      "/users/:id"
      (fun ctx ->
         let id =
           match Ax_core.Context.param ctx "id" with
           | Some s -> s
           | None -> "?"
         in
         Response.make
           Status.ok
           Headers.empty
           (Body.of_string (Printf.sprintf "user=%s" id)))
      app
  in
  let req path =
    Request.make
      Method.Get
      (Request.Target.make path)
      Version.Http11
      Headers.empty
      Body.empty
  in
  let show resp =
    Printf.sprintf
      "status=%d body=%S"
      (Status.code (Response.status resp))
      (match Body.take (Response.body resp) with
       | Some s -> s
       | None -> "<taken>")
  in
  print_endline ("GET /users/42 -> " ^ show (Ax_core.App.handle app (req "/users/42")));
  print_endline ("GET /missing -> " ^ show (Ax_core.App.handle app (req "/missing")));
  [%expect
    {|
    GET /users/42 -> status=200 body="user=42"
    GET /missing -> status=404 body="404 Not Found"
    |}]
;;

(* ---------- split_path oracle (audit: custom splitter vs reference) ---------- *)

let ref_split_path s =
  match String.split_on_char '/' s with
  | [] -> []
  | _ :: rest -> rest
;;

let gen_spath_seg =
  QCheck.map
    (fun (empty, s) -> if empty then "" else s)
    (QCheck.pair QCheck.bool token_string)
;;

let gen_spath =
  QCheck.map
    (fun segs -> "/" ^ String.concat "/" segs)
    (QCheck.list_size (QCheck.Gen.int_range 0 6) gen_spath_seg)
;;

let%expect_test "split_path edge cases" =
  List.iter
    (fun p ->
       Printf.printf
         "%S -> %s\n"
         p
         (String.concat
            " "
            (List.map (fun s -> "\"" ^ s ^ "\"") (Path_pattern.split_path p))))
    [ "/"; "//"; "/a/"; "/a//b"; "/x/y/z"; "/a/b/" ];
  [%expect
    {|
    "/" -> ""
    "//" -> "" ""
    "/a/" -> "a" ""
    "/a//b" -> "a" "" "b"
    "/x/y/z" -> "x" "y" "z"
    "/a/b/" -> "a" "b" ""
    |}]
;;

let%expect_test "split_path matches reference splitter" =
  QCheck.Test.check_exn
    (QCheck.Test.make ~name:"split_path oracle" ~count:500 gen_spath (fun path ->
       Path_pattern.split_path path = ref_split_path path));
  [%expect {||}]
;;
