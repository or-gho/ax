open Ax_io

(* ---------- helpers ---------- *)

external c_setenv : string -> string -> unit = "ax_setenv"
external c_unsetenv : string -> unit = "ax_unsetenv"

let alloc_delta f =
  let before = Gc.allocated_bytes () in
  let r = f () in
  let words =
    int_of_float
      ((Gc.allocated_bytes () -. before)
      /. Float.of_int (Sys.word_size / 8))
  in
  r, words
;;

let socketpair () =
  let a, b = Unix.socketpair Unix.PF_UNIX Unix.SOCK_STREAM 0 in
  a, b
;;

let write_byte fd = Unix.write fd (Bytes.create 1) 0 1 |> ignore

(* Waits until [fd] reports read readiness on [p]; returns flag bits. *)
let wait_read p fd ~id ~timeout_ms =
  Poller.add p fd ~id ~read:true ~write:false;
  let n = Poller.wait p ~timeout_ms in
  let rec find i =
    if i >= n
    then -1
    else if Poller.event_id p i = id
    then Poller.event_flags p i
    else find (i + 1)
  in
  find 0
;;

(* ---------- basic backend ---------- *)

let%expect_test "create reports a supported backend" =
  let p = Poller.create () ~max_events:16 in
  let name = Poller.backend_name p in
  (* Snapshot must be backend-agnostic: AX_POLLER may force any backend. *)
  let ok = List.mem name [ "epoll"; "kqueue"; "poll" ] in
  Printf.printf "supported=%b\n" ok;
  [%expect
    {|
    supported=true
    |}];
  Poller.close p
;;

(* ---------- add / modify / remove ---------- *)

let%expect_test "add then remove: no events reported" =
  let p = Poller.create () ~max_events:16 in
  let a, b = socketpair () in
  Poller.add p b ~id:7 ~read:true ~write:false;
  Poller.remove p b;
  write_byte a;
  let n = Poller.wait p ~timeout_ms:0 in
  Printf.printf "n=%d\n" n;
  [%expect
    {|
    n=0
    |}];
  Poller.close p;
  Unix.close a;
  Unix.close b
;;

let%expect_test "read readiness after peer write" =
  let p = Poller.create () ~max_events:16 in
  let a, b = socketpair () in
  write_byte a;
  let flags = wait_read p b ~id:3 ~timeout_ms:1000 in
  Printf.printf
    "flags=%d read=%b write=%b\n"
    flags
    (flags land Poller.flag_read <> 0)
    (flags land Poller.flag_write <> 0);
  [%expect
    {|
    flags=1 read=true write=false
    |}];
  Poller.close p;
  Unix.close a;
  Unix.close b
;;

let%expect_test "modify switches read-only to read+write" =
  let p = Poller.create () ~max_events:16 in
  let a, b = socketpair () in
  Poller.add p b ~id:5 ~read:true ~write:false;
  Poller.modify p b ~id:5 ~read:true ~write:true;
  (* pending read data + writable buffer => both flags *)
  write_byte a;
  let n = Poller.wait p ~timeout_ms:1000 in
  let rec find i =
    if i >= n
    then -1
    else if Poller.event_id p i = 5
    then Poller.event_flags p i
    else find (i + 1)
  in
  let flags = find 0 in
  Printf.printf "flags=%d\n" flags;
  [%expect
    {|
    flags=3
    |}];
  Poller.close p;
  Unix.close a;
  Unix.close b
;;

let%expect_test "write-only interest reports write readiness" =
  let p = Poller.create () ~max_events:16 in
  let a, b = socketpair () in
  Poller.add p b ~id:9 ~read:false ~write:true;
  let n = Poller.wait p ~timeout_ms:1000 in
  let rec find i =
    if i >= n
    then -1
    else if Poller.event_id p i = 9
    then Poller.event_flags p i
    else find (i + 1)
  in
  let flags = find 0 in
  Printf.printf "flags=%d\n" flags;
  [%expect
    {|
    flags=2
    |}];
  Poller.close p;
  Unix.close a;
  Unix.close b
;;

(* ---------- simultaneous read+write ---------- *)

let%expect_test "simultaneous read and write readiness coalesce" =
  let p = Poller.create () ~max_events:16 in
  let a, b = socketpair () in
  write_byte a;
  Poller.add p b ~id:4 ~read:true ~write:true;
  let n = Poller.wait p ~timeout_ms:1000 in
  let rec find i =
    if i >= n
    then -1, false
    else if Poller.event_id p i = 4
    then Poller.event_flags p i, true
    else find (i + 1)
  in
  let flags, seen = find 0 in
  Printf.printf
    "seen=%b flags=%d read=%b write=%b\n"
    seen
    flags
    (flags land Poller.flag_read <> 0)
    (flags land Poller.flag_write <> 0);
  [%expect
    {|
    seen=true flags=3 read=true write=true
    |}];
  Poller.close p;
  Unix.close a;
  Unix.close b
;;

(* ---------- fd reuse ---------- *)

let%expect_test "fd reuse: removed fd number re-registered cleanly" =
  let p = Poller.create () ~max_events:16 in
  let a1, b1 = socketpair () in
  let old = Poller.descr_of_fd b1 in
  Poller.add p b1 ~id:11 ~read:true ~write:false;
  Poller.remove p b1;
  Unix.close b1;
  (* Reopen until the OS recycles [old] — lowest-free-fd makes this
     essentially deterministic; the recycled number lands on whichever
     end of the new pair gets the lower descriptor. *)
  let rec reopen tries =
    let a2, b2 = socketpair () in
    let da = Poller.descr_of_fd a2
    and db = Poller.descr_of_fd b2 in
    if da = old || db = old
    then a2, b2, da = old, tries
    else (
      Unix.close a2;
      Unix.close b2;
      if tries > 16 then failwith "fd reuse never happened" else reopen (tries + 1))
  in
  let a2, b2, reused_a, tries = reopen 0 in
  (* Whichever end recycled [old] is the one to re-register; its peer
     supplies the readability trigger. *)
  let target, peer = if reused_a then a2, b2 else b2, a2 in
  Printf.printf "reused=%b tries=%d\n" reused_a tries;
  (* Old registration is gone: re-adding the recycled fd number under a
     new id must report cleanly. *)
  write_byte peer;
  let flags = wait_read p target ~id:12 ~timeout_ms:1000 in
  Printf.printf "flags=%d\n" flags;
  [%expect
    {|
    reused=true tries=0
    flags=1
    |}];
  Poller.close p;
  Unix.close a1;
  Unix.close a2;
  Unix.close b2
;;

(* ---------- cross-domain wakeup ---------- *)

let%expect_test "cross-domain wakeup interrupts wait < 50ms" =
  let p = Poller.create () ~max_events:16 in
  let a, b = socketpair () in
  Poller.add p b ~id:2 ~read:true ~write:false;
  let t0 = Unix.gettimeofday () in
  let d =
    (Domain.spawn[@alert "-unsafe_multidomain-do_not_spawn_domains"]) (fun () ->
      let n = Poller.wait p ~timeout_ms:5000 in
      Unix.gettimeofday () -. t0, n)
  in
  Unix.sleepf 0.02;
  Poller.wakeup p;
  let elapsed, n = Domain.join d in
  Printf.printf "ok=%b n=%d\n" (elapsed < 0.050 && n = 0) n;
  [%expect
    {|
    ok=true n=0
    |}];
  Poller.close p;
  Unix.close a;
  Unix.close b
;;

(* ---------- forced backend / env errors ---------- *)

let%expect_test "forced backends never silently fall back" =
  (* A forced backend must either be created under its own name or fail
     explicitly — a silent fallback to another backend is a contract
     violation. Deterministic on every host: supported backends report
     their own name, unsupported ones are rejected. *)
  let probe b =
    match
      try Ok (Poller.create ~backend:b () ~max_events:8) with
      | Failure msg -> Error msg
    with
    | Ok p ->
      let name = Poller.backend_name p in
      Poller.close p;
      name
      =
        (match b with
        | Poller.Epoll -> "epoll"
        | Poller.Kqueue -> "kqueue"
        | Poller.Poll -> "poll"
        | Poller.Auto -> assert false)
    | Error msg -> msg <> ""
  in
  Printf.printf "ok=%b\n" (probe Poller.Epoll && probe Poller.Kqueue && probe Poller.Poll);
  [%expect
    {|
    ok=true
    |}];
  ()
;;

let%expect_test "malformed AX_POLLER fails explicitly" =
  c_setenv "AX_POLLER" "bogus";
  (match
     try
       let _ = Poller.create () ~max_events:8 in
       "no-error"
     with
     | Invalid_argument msg -> msg
   with
   | "no-error" -> print_string "unexpected success\n"
   | msg -> Printf.printf "env: %s\n" msg);
  c_unsetenv "AX_POLLER";
  [%expect
    {|
    env: AX_POLLER: unknown backend bogus
    |}];
  ()
;;

(* ---------- zero-allocation wait steady state ---------- *)

let%expect_test "wait + event_id + event_flags allocate 0 words" =
  let p = Poller.create () ~max_events:16 in
  let a, b = socketpair () in
  Poller.add p b ~id:6 ~read:true ~write:false;
  (* Fill the socket once; since we never drain it the fd stays
     read-ready for every level-triggered wait. *)
  let buf = Bytes.create 4096 in
  Unix.write a buf 0 4096 |> ignore;
  let round () =
    let n = Poller.wait p ~timeout_ms:0 in
    for i = 0 to n - 1 do
      ignore (Poller.event_id p i);
      ignore (Poller.event_flags p i)
    done;
    n
  in
  (* Warm up so one-time runtime costs stay out of the window. *)
  for _ = 1 to 50 do
    ignore (round ())
  done;
  let measure f iters =
    let nready = ref 0 in
    let _, words =
      alloc_delta (fun () ->
        for _ = 1 to iters do
          nready := !nready + f ()
        done)
    in
    words, !nready
  in
  let noop () = 0 in
  (* [measure] includes ~12 words of constant harness overhead (float
     boxing around [Gc.allocated_bytes]); the invariant is that the
     poller loop costs the same as an empty loop at both scales. *)
  let c2k, _ = measure noop 2000 in
  let c20k, _ = measure noop 20000 in
  let w2k, e2k = measure round 2000 in
  let w20k, e20k = measure round 20000 in
  Printf.printf
    "d2000=%d d20000=%d e2000=%d e20000=%d\n"
    (w2k - c2k)
    (w20k - c20k)
    e2k
    e20k;
  [%expect
    {|
    d2000=0 d20000=0 e2000=2000 e20000=20000
    |}];
  Poller.close p;
  Unix.close a;
  Unix.close b
;;

let%expect_test "hardening: create airlocks, wakeup coalescing, close idempotency" =
  let ex f =
    try
      f ();
      "ok"
    with
    | e -> Printexc.to_string e
  in
  Printf.printf "max0=%s\n" (ex (fun () -> Poller.create () ~max_events:0 |> ignore));
  Printf.printf "maxneg=%s\n" (ex (fun () -> Poller.create () ~max_events:(-1) |> ignore));
  Printf.printf
    "maxbig=%s\n"
    (ex (fun () -> Poller.create () ~max_events:1_000_001 |> ignore));
  let a, b = socketpair () in
  let p = Poller.create () ~max_events:8 in
  Poller.add p b ~id:7 ~read:true ~write:false;
  write_byte a;
  (* Three wakeups must coalesce into a single drained descriptor event:
     [wait] still reports only the user fd. *)
  Poller.wakeup p;
  Poller.wakeup p;
  Poller.wakeup p;
  let n = Poller.wait p ~timeout_ms:1000 in
  let flags = Poller.event_flags p 0 in
  Printf.printf
    "n=%d id=%d read=%b\n"
    n
    (Poller.event_id p 0)
    (flags land Poller.flag_read <> 0);
  (* Idempotent close; wakeup on a closed poller is a safe no-op. *)
  Poller.close p;
  Poller.close p;
  Poller.wakeup p;
  Unix.close a;
  Unix.close b;
  [%expect
    {|
    max0=Invalid_argument("ax_poller_create: max_events out of range")
    maxneg=Invalid_argument("ax_poller_create: max_events out of range")
    maxbig=Invalid_argument("ax_poller_create: max_events out of range")
    n=1 id=7 read=true
    |}]
;;
