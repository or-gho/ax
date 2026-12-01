(* Minimal benchmark harness: Stdlib + Unix + Gc only.
   Runs identically on stock OCaml and OxCaml. *)

type t =
  { name : string
  ; iterations : int
  ; seconds : float
  ; ops_per_sec : float
  ; ns_per_op : float
  ; words_per_op : float
  }

let now () = Unix.gettimeofday ()

let alloc_words f n =
  let s0 = Gc.quick_stat () in
  for _ = 1 to n do
    ignore (f ())
  done;
  let s1 = Gc.quick_stat () in
  s1.Gc.minor_words -. s0.Gc.minor_words
;;

(* Empty-loop overhead for [n] iterations, subtracted from measured allocs
   so [words_per_op] reflects only the benchmarked work. *)
let baseline_overhead n = alloc_words (fun () -> ()) n

let measure name ~warmup ~iters f =
  for _ = 1 to warmup do
    ignore (f ())
  done;
  Gc.full_major ();
  let overhead = baseline_overhead iters in
  let s0 = Gc.quick_stat () in
  let t0 = now () in
  for _ = 1 to iters do
    ignore (f ())
  done;
  let secs = now () -. t0 in
  let s1 = Gc.quick_stat () in
  let words =
    Float.max
      0.0
      ((s1.Gc.minor_words -. s0.Gc.minor_words -. overhead) /. float_of_int iters)
  in
  { name
  ; iterations = iters
  ; seconds = secs
  ; ops_per_sec = float_of_int iters /. secs
  ; ns_per_op = secs *. 1e9 /. float_of_int iters
  ; words_per_op = words
  }
;;

let print_table results =
  print_endline "| Benchmark | Iterations | ops/sec | ns/op | words/op |";
  print_endline "|---|---:|---:|---:|---:|";
  List.iter
    (fun r ->
       Printf.printf
         "| %s | %d | %.0f | %.1f | %.2f |\n"
         r.name
         r.iterations
         r.ops_per_sec
         r.ns_per_op
         r.words_per_op)
    results
;;
