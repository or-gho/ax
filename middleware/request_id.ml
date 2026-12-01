let key : string Ax_core.Context.key = Ax_core.Context.create_key "ax.request_id"
let get ctx = Ax_core.Context.get ctx key
let counter = Atomic.make 0

(* Immutable startup prefix (pid ^ time) + domain-safe atomic counter: no
   per-request PRNG state, so the default generator stays portable. *)
let boot_prefix =
  let t = int_of_float (Unix.gettimeofday () *. 1000.) in
  Printf.sprintf "%04x" (Unix.getpid () lxor t land 0xffff)
;;

let generate_id () =
  let n = Atomic.fetch_and_add counter 1 in
  Printf.sprintf "req-%s-%x" boot_prefix n
;;

(* Safe printable token: 1..128 chars, all in ASCII 33..126 (no CTLs,
   whitespace, or DEL) — safe to echo into a response header. *)
let valid_id s =
  let n = String.length s in
  n >= 1
  && n <= 128
  &&
  let rec go i =
    i >= n
    ||
    let c = Char.code s.[i] in
    c >= 33 && c <= 126 && go (i + 1)
  in
  go 0
;;

(* The middleware owns the correlation ID: any handler-set value for [name]
   is replaced so the emitted header is always [value]. *)
let set_header name value headers =
  let lname = String.lowercase_ascii name in
  let kept =
    Ax_types.Headers.fold
      (fun acc n v -> if String.lowercase_ascii n = lname then acc else (n, v) :: acc)
      []
      headers
  in
  match Ax_types.Headers.of_list (List.rev kept) with
  | Ok h ->
    (match Ax_types.Headers.add name value h with
     | Ok h -> h
     | Error _ -> headers)
  | Error _ -> headers
;;

let layer
      ?(header = "x-request-id")
      ?(trust_incoming = true)
      ?(generate = generate_id)
      ()
      inner
      ctx
  =
  let incoming = if trust_incoming then Ax_core.Context.header ctx header else None in
  let rid =
    match incoming with
    | Some v when valid_id v -> v
    | _ ->
      let g = generate () in
      if valid_id g then g else generate_id ()
  in
  let ctx' = Ax_core.Context.set ctx key rid in
  let resp = inner ctx' in
  let h = set_header header rid (Ax_types.Response.headers resp) in
  Ax_types.Response.make
    ~version:(Ax_types.Response.version resp)
    (Ax_types.Response.status resp)
    h
    (Ax_types.Response.body resp)
;;

let default = layer ()
