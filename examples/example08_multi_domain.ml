open Ax

let hits = Atomic.make 0

let request_counter () =
  let next = Atomic.make 0 in
  fun next_handler ->
    fun ctx ->
      let n = Atomic.fetch_and_add next 1 in
      Response.with_header "x-request-id" (string_of_int n) (next_handler ctx)

let () =
  let principal_key = Context.create_key "principal" in
  let auth =
    Auth.bearer ~key:principal_key ~verify:(fun token ->
        if token = "s3cret" then Ok "demo-user"
        else Error (Response.text ~status:Status.unauthorized "bad token"))
  in
  let profile ctx =
    match Context.get ctx principal_key with
    | Some user -> Response.text ("hello " ^ user)
    | None -> Response.text ~status:Status.unauthorized "no principal"
  in
  let app =
    App.create ()
    |> fun a ->
      App.use a
        (Logger.make ~sink:(fun _ -> ignore (Atomic.fetch_and_add hits 1)) ())
    |> fun a -> App.use a (Cors.make ())
    |> fun a -> App.use a (request_counter ())
    |> fun a -> App.use a auth
    |> fun a -> App.get a "/profile" profile
  in
  let headers =
    match
      Headers.of_list
        [ ("authorization", "Bearer s3cret")
        ; ("accept", "text/plain")
        ]
    with
    | Ok h -> h
    | Error e -> failwith e
  in
  let request () =
    Request.make Method.Get
      (Request.Target.make ~path:"/profile" ~query:"")
      Version.Http11 headers Body.empty
  in
  let handle_n n =
    let ok = ref 0 in
    for _ = 1 to n do
      let resp = App.handle app (request ()) in
      if Status.code (Response.status resp) = 200 then incr ok
    done;
    !ok
  in
  let workers = min 4 (Domain.recommended_domain_count ()) in
  let per_worker = 250 in
  let domains =
    List.init workers (fun _ ->
        (Domain.spawn[@alert "-unsafe_multidomain-do_not_spawn_domains"])
          (fun () -> handle_n per_worker))
  in
  let total = List.fold_left ( + ) 0 (List.map Domain.join domains) in
  Printf.printf "workers=%d requests=%d status200=%d log_events=%d\n"
    workers (workers * per_worker) total (Atomic.get hits)
