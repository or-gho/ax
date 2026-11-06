let make ?sink () =
  let sink =
    match sink with
    | Some f -> f
    | None -> print_endline
  in
  fun inner ctx ->
    let req = Core.Context.request ctx in
    let target = Ax_types.Request.target req in
    let query = Ax_types.Request.Target.query target in
    let path =
      Ax_types.Request.Target.path target
      ^ (if query = "" then "" else "?" ^ query)
    in
    let t0 = Unix.gettimeofday () in
    let resp = inner ctx in
    let elapsed_ms = (Unix.gettimeofday () -. t0) *. 1000.0 in
    let line =
      Printf.sprintf
        "%s %s -> %d (%.1fms)"
        (Ax_types.Method.to_string (Ax_types.Request.method_ req))
        path
        (Ax_types.Status.code (Ax_types.Response.status resp))
        elapsed_ms
    in
    (try sink line with _ -> ());
    resp
