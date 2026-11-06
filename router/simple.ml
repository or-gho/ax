type 'h route = {
  method_ : Ax_types.Method.t;
  source : string;
  pattern : Path_pattern.t;
  value : 'h;
}

type 'h t = { mutable routes : 'h route list }

type 'h outcome =
  | Match of 'h * Params.t
  | No_match
  | Method_not_allowed of Ax_types.Method.t list

let create () = { routes = [] }

let add router method_ source value =
  match Path_pattern.compile source with
  | Error e -> Error e
  | Ok pattern ->
    if
      List.exists
        (fun route -> route.method_ = method_ && route.source = source)
        router.routes
    then Error "duplicate route"
    else begin
      router.routes <- router.routes @ [{ method_; source; pattern; value }];
      Ok router
    end

let canonical_methods routes =
  routes
  |> List.map (fun route -> route.method_)
  |> List.sort_uniq compare

let lookup router method_ path =
  let path_matches =
    List.filter_map
      (fun route ->
        match Path_pattern.match_path route.pattern path with
        | Some params -> Some (route, params)
        | None -> None)
      router.routes
  in
  match List.find_opt (fun (route, _) -> route.method_ = method_) path_matches with
  | Some (route, params) ->
    assert (route.method_ = method_);
    Match (route.value, params)
  | None ->
    match path_matches with
    | [] -> No_match
    | _ ->
      let allowed = canonical_methods (List.map fst path_matches) in
      assert (not (List.exists (fun m -> m = method_) allowed));
      Method_not_allowed allowed
