module StringMap = Map.Make (String)

type state =
  { tokens : int64 (* milli-tokens; [capacity * 1000] at full *)
  ; last_ms : int64
  }

type bucket = { state : state Atomic.t }

type config =
  { capacity : int
  ; refill_per_sec : int
  ; max_keys : int
  ; key : Ax_core.Context.t -> string
  ; now_ms : unit -> int64
  }

let first_xff_hop v =
  let rec upto i = if i >= String.length v || v.[i] = ',' then i else upto (i + 1) in
  String.trim (String.sub v 0 (upto 0))
;;

let default_key ctx =
  let req = Ax_core.Context.request ctx in
  match Ax_types.Headers.get (Ax_types.Request.headers req) "x-forwarded-for" with
  | Some v ->
    let hop = first_xff_hop v in
    if hop = "" then "global" else hop
  | None -> "global"
;;

let default_config =
  { capacity = 60
  ; refill_per_sec = 1
  ; max_keys = 10_000
  ; key = default_key
  ; now_ms = (fun () -> Int64.of_float (Unix.gettimeofday () *. 1000.))
  }
;;

type verdict =
  | Allow of int
  (* whole tokens left after consuming one *)
  | Deny of int64
(* topped-up milli-tokens, < 1000 *)

(* Lock-free token bucket: the key table is an immutable [StringMap.t]
   swapped via [Atomic.compare_and_set] (copy-on-write, only on first sight
   of a key), and each bucket is a single [Atomic.t] state record updated
   by CAS. Denied requests are read-only — refill accrues lazily from
   [last_ms], so no write is needed until a token is actually consumed. *)
let layer ?(config = default_config) () =
  assert (config.capacity > 0);
  assert (config.refill_per_sec > 0);
  assert (config.max_keys > 0);
  let capacity_milli = Int64.mul (Int64.of_int config.capacity) 1000L in
  let refill_per_ms = Int64.of_int config.refill_per_sec in
  (* Milli-ms after which a bucket is guaranteed full; capping [elapsed]
     here keeps [elapsed * refill_per_ms] far from int64 overflow. *)
  let full_ms = Int64.add (Int64.div capacity_milli refill_per_ms) 1L in
  let table = Atomic.make StringMap.empty in
  let new_bucket now =
    { state = Atomic.make { tokens = capacity_milli; last_ms = now } }
  in
  (* Victim for a full table: prefer a bucket that has refilled to capacity
     ("expired" — evicting it loses nothing), then the stalest [last_ms];
     deterministic tie-break on the key. *)
  let pick_victim now snap =
    let best = ref None in
    StringMap.iter
      (fun k b ->
         let st = Atomic.get b.state in
         let elapsed =
           let e = Int64.sub now st.last_ms in
           if Int64.compare e 0L <= 0 then 0L else Int64.min e full_ms
         in
         let topped =
           Int64.min
             capacity_milli
             (Int64.add st.tokens (Int64.mul elapsed refill_per_ms))
         in
         let expired = Int64.compare topped capacity_milli >= 0 in
         let better =
           match !best with
           | None -> true
           | Some (be, bl, bk) ->
             (expired && not be)
             || (expired = be && Int64.compare st.last_ms bl < 0)
             || (expired = be
                 && Int64.compare st.last_ms bl = 0
                 && String.compare k bk < 0)
         in
         if better then best := Some (expired, st.last_ms, k))
      snap;
    match !best with
    | Some (_, _, k) -> k
    | None -> assert false
  in
  let rec find_or_insert now k =
    let snap = Atomic.get table in
    match StringMap.find_opt k snap with
    | Some b -> b
    | None ->
      let grown =
        if StringMap.cardinal snap >= config.max_keys
        then StringMap.remove (pick_victim now snap) snap
        else snap
      in
      let b = new_bucket now in
      let next = StringMap.add k b grown in
      if Atomic.compare_and_set table snap next then b else find_or_insert now k
  in
  let check now k =
    let b = find_or_insert now k in
    let rec attempt () =
      let st = Atomic.get b.state in
      let elapsed =
        let e = Int64.sub now st.last_ms in
        if Int64.compare e 0L <= 0 then 0L else Int64.min e full_ms
      in
      let topped =
        Int64.min capacity_milli (Int64.add st.tokens (Int64.mul elapsed refill_per_ms))
      in
      if Int64.compare topped 1000L >= 0
      then (
        let remaining = Int64.sub topped 1000L in
        if Atomic.compare_and_set b.state st { tokens = remaining; last_ms = now }
        then Allow (Int64.to_int (Int64.div remaining 1000L))
        else attempt ())
      else Deny topped
    in
    attempt ()
  in
  let status_too_many_requests =
    match Ax_types.Status.of_int 429 with
    | Some s -> s
    | None -> assert false
  in
  fun inner ctx ->
    let req = Ax_core.Context.request ctx in
    let now = config.now_ms () in
    match check now (config.key ctx) with
    | Allow remaining ->
      let resp = inner ctx in
      let resp =
        Ax_types.Response.with_header
          "x-ratelimit-limit"
          (string_of_int config.capacity)
          resp
      in
      Ax_types.Response.with_header "x-ratelimit-remaining" (string_of_int remaining) resp
    | Deny topped ->
      let deficit = Int64.sub 1000L topped in
      (* milli-tokens needed / milli-tokens per ms = wait in ms, rounded up *)
      let wait_ms =
        Int64.div (Int64.add deficit (Int64.sub refill_per_ms 1L)) refill_per_ms
      in
      let secs = Int64.div (Int64.add wait_ms 999L) 1000L in
      let retry_after = Int64.max 1L secs in
      assert (Int64.compare retry_after 1L >= 0);
      Ax_types.Response.make
        ~version:(Ax_types.Request.version req)
        status_too_many_requests
        (Ax_types.Headers.of_list_exn
           [ "retry-after", Int64.to_string retry_after
           ; "x-ratelimit-limit", string_of_int config.capacity
           ; "x-ratelimit-remaining", "0"
           ])
        Ax_types.Body.empty
;;
