(* Allocation regression guards for the HTTP/1.1 keep-alive hot path. *)

let alloc_delta f =
  let a = Gc.allocated_bytes () in
  f ();
  let b = Gc.allocated_bytes () in
  let c = Gc.allocated_bytes () in
  let d = Gc.allocated_bytes () in
  b -. a -. (d -. c)
;;

let%expect_test "static GET /ping keep-alive stays under allocation ceiling" =
  let app =
    Ax_core.App.create ()
    |> Ax_core.App.get "/ping" (fun _ -> Ax_types.Response.text "pong")
  in
  let slab = Bytes.create 32768 in
  let conn = Ax_io.Connection.create ~write_slab:slab app in
  let req = Bytes.of_string "GET /ping HTTP/1.1\r\nHost: x\r\n\r\n" in
  let out = Bytes.create 65536 in
  let cycle () =
    Ax_io.Connection.feed conn req ~off:0 ~len:(Bytes.length req);
    while Ax_io.Connection.readable conn > 0 do
      ignore (Ax_io.Connection.read_out conn out ~off:0 ~len:(Bytes.length out))
    done
  in
  (* Warm up first-use caches (parser, date cache, response headers). *)
  for _ = 1 to 200 do
    cycle ()
  done;
  let iters = 2000 in
  let bytes =
    alloc_delta (fun () ->
      for _ = 1 to iters do
        cycle ()
      done)
  in
  let per_cycle = int_of_float (bytes /. float_of_int iters) in
  Printf.printf "static_ping_bytes_per_cycle=%d\n" per_cycle;
  assert (per_cycle > 0);
  assert (per_cycle < 1800);
  [%expect {| static_ping_bytes_per_cycle=1704 |}]
;;
