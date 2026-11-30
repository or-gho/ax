type config = {
  allowed_origins : string list;
  allowed_methods : Ax_types.Method.t list;
  allowed_headers : string list;
  max_age_seconds : int option;
}

let default = {
  allowed_origins = [ "*" ];
  allowed_methods =
    [
      Ax_types.Method.Get;
      Ax_types.Method.Post;
      Ax_types.Method.Put;
      Ax_types.Method.Delete;
      Ax_types.Method.Patch;
      Ax_types.Method.Head;
      Ax_types.Method.Options;
    ];
  allowed_headers = [ "*" ];
  max_age_seconds = None;
}

let add_header name value headers =
  match Ax_types.Headers.add name value headers with
  | Ok h -> h
  | Error _ -> headers

let origin_allowed cfg origin =
  List.mem "*" cfg.allowed_origins
  || (match origin with
     | Some o -> List.mem o cfg.allowed_origins
     | None -> false)

let allow_origin_value cfg origin =
  if List.mem "*" cfg.allowed_origins then "*"
  else match origin with Some o -> o | None -> ""

let is_preflight req =
  Ax_types.Request.method_ req = Ax_types.Method.Options
  && Ax_types.Headers.mem (Ax_types.Request.headers req) "origin"
  && Ax_types.Headers.mem (Ax_types.Request.headers req)
       "access-control-request-method"

let allow_origin_headers cfg req =
  let hs = Ax_types.Request.headers req in
  let origin = Ax_types.Headers.get hs "origin" in
  let h = ref Ax_types.Headers.empty in
  if origin_allowed cfg origin then begin
    h := add_header "access-control-allow-origin" (allow_origin_value cfg origin) !h;
    (match origin with
     | Some _ when not (List.mem "*" cfg.allowed_origins) ->
       h := add_header "vary" "Origin" !h
     | _ -> ())
  end;
  !h

let preflight_headers cfg req =
  let hs = Ax_types.Request.headers req in
  let h = ref (allow_origin_headers cfg req) in
  h :=
    add_header
      "access-control-allow-methods"
      (String.concat " " (List.map Ax_types.Method.to_string cfg.allowed_methods))
      !h;
  (match cfg.allowed_headers with
   | [ "*" ] ->
     (match Ax_types.Headers.get hs "access-control-request-headers" with
      | Some rh -> h := add_header "access-control-allow-headers" rh !h
      | None -> ())
   | hdrs ->
     h :=
       add_header
         "access-control-allow-headers"
         (String.concat ", " hdrs)
         !h);
  (match cfg.max_age_seconds with
   | Some s -> h := add_header "access-control-max-age" (string_of_int s) !h
   | None -> ());
  !h


(* When ["*"] is an allowed origin the emitted headers are constant:
   [allow_origin_value] is always ["*"] and the [Vary: Origin] branch
   requires a non-["*"] origin list, so the set can be built once. *)
let make ?config () =
  let cfg = match config with Some c -> c | None -> default in
  let const_extra =
    if List.mem "*" cfg.allowed_origins then
      Some (Ax_types.Headers.of_list_exn [ ("access-control-allow-origin", "*") ])
    else None
  in
  fun inner ctx ->
    let req = Core.Context.request ctx in
    if is_preflight req then
      Ax_types.Response.make
        ~version:(Ax_types.Request.version req)
        Ax_types.Status.no_content
        (preflight_headers cfg req)
        Ax_types.Body.empty
    else
      let resp = inner ctx in
      let extra =
        match const_extra with
        | Some h -> h
        | None -> allow_origin_headers cfg req
      in
      if Ax_types.Headers.length extra = 0 then resp
      else begin
        let merged =
          Ax_types.Headers.append (Ax_types.Response.headers resp) extra
        in
        (* Caller-side airlock: a non-empty [extra] always carries
           [access-control-allow-origin] (see [allow_origin_headers]). *)
        assert
          (Option.is_some
             (Ax_types.Headers.get merged "access-control-allow-origin"));
        Ax_types.Response.make
          ~version:(Ax_types.Response.version resp)
          (Ax_types.Response.status resp)
          merged
          (Ax_types.Response.body resp)
      end
