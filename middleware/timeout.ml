exception Timed_out

let deadline_key : int64 Ax_core.Context.key =
  Ax_core.Context.create_key "ax.timeout.deadline"
;;

let default_now_ms () = Int64.of_float (Unix.gettimeofday () *. 1000.)

let status_gateway_timeout =
  match Ax_types.Status.of_int 504 with
  | Some s -> s
  | None -> assert false
;;

let default_reject _ctx =
  Ax_types.Response.text ~status:status_gateway_timeout "Gateway Timeout"
;;

let deadline_ms ctx = Ax_core.Context.get ctx deadline_key

let make ?(now_ms = default_now_ms) ?(on_reject = default_reject) timeout_ms =
  if timeout_ms <= 0 then invalid_arg "Timeout.make: timeout_ms must be > 0";
  fun inner ctx ->
    let fresh = Int64.add (now_ms ()) (Int64.of_int timeout_ms) in
    let deadline =
      match deadline_ms ctx with
      | Some outer -> Int64.min outer fresh
      | None -> fresh
    in
    let ctx' = Ax_core.Context.set ctx deadline_key deadline in
    try
      let resp = inner ctx' in
      if now_ms () > deadline then on_reject ctx' else resp
    with
    | Timed_out -> on_reject ctx'
;;

let remaining_ms ?(now_ms = default_now_ms) ctx =
  match deadline_ms ctx with
  | None -> None
  | Some d -> Some (Int64.max 0L (Int64.sub d (now_ms ())))
;;

let check ?(now_ms = default_now_ms) ctx =
  match deadline_ms ctx with
  | Some d when now_ms () > d -> raise Timed_out
  | _ -> ()
;;
