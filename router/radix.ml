module StringMap = Map.Make (String)

type 'h terminal = {
  seq : int;
  method_ : Ax_types.Method.t;
  value : 'h;
  param_count : int;
}

type 'h node = {
  statics : 'h node StringMap.t;
  params : (string * 'h node) list;
  exact : 'h terminal list;
  wild : 'h terminal list;
}

type 'h t = {
  root : 'h node;
  next_seq : int;
  registered : (Ax_types.Method.t * string) list;
}

type 'h outcome =
  | Match of 'h * Params.t
  | No_match
  | Method_not_allowed of Ax_types.Method.t list

let new_node () =
  { statics = StringMap.empty; params = []; exact = []; wild = [] }

let create () = { root = new_node (); next_seq = 0; registered = [] }

let wildcard_last segs =
  let rec go = function
    | [] -> true
    | [ Path_pattern.Wildcard ] -> true
    | Path_pattern.Wildcard :: _ -> false
    | _ :: rest -> go rest
  in
  go segs

let param_names segs =
  List.filter_map
    (function Path_pattern.Param name -> Some name | _ -> None)
    segs

let rec insert node segs method_ value seq param_count =
  match segs with
  | [] ->
    { node with
      exact = { seq; method_; value; param_count } :: node.exact }
  | Path_pattern.Wildcard :: rest ->
    assert (rest = []);
    { node with
      wild = { seq; method_; value; param_count } :: node.wild }
  | Path_pattern.Static s :: rest ->
    let child =
      match StringMap.find_opt s node.statics with
      | Some child -> child
      | None -> new_node ()
    in
    let child = insert child rest method_ value seq param_count in
    { node with statics = StringMap.add s child node.statics }
  | Path_pattern.Param name :: rest ->
    let existing = List.find_opt (fun (n, _) -> n = name) node.params in
    let child =
      match existing with
      | Some (_, child) -> child
      | None -> new_node ()
    in
    let child = insert child rest method_ value seq param_count in
    let params =
      match existing with
      | Some _ ->
        List.map
          (fun (n, c) -> if n = name then (n, child) else (n, c))
          node.params
      | None -> (name, child) :: node.params
    in
    { node with params }

let add router method_ source value =
  match Path_pattern.compile source with
  | Error e -> Error e
  | Ok pattern ->
    if
      List.exists
        (fun (m, s) -> m = method_ && s = source)
        router.registered
    then Error "duplicate route"
    else begin
      let segs = Path_pattern.segments pattern in
      let names = param_names segs in
      assert
        (List.length names = List.length (List.sort_uniq compare names));
      assert (wildcard_last segs);
      let root =
        insert router.root segs method_ value router.next_seq
          (List.length names)
      in
      Ok
        { root;
          next_seq = router.next_seq + 1;
          registered = (method_, source) :: router.registered }
    end

let rec collect node segs acc acc_cands =
  let acc_cands =
    List.fold_left (fun cs t -> (t, acc) :: cs) acc_cands node.wild
  in
  match segs with
  | [] ->
    List.fold_left (fun cs t -> (t, acc) :: cs) acc_cands node.exact
  | head :: rest ->
    let acc_cands =
      match StringMap.find_opt head node.statics with
      | Some child -> collect child rest acc acc_cands
      | None -> acc_cands
    in
    if head = "" then acc_cands
    else
      List.fold_left
        (fun cs (name, child) ->
          collect child rest ((name, head) :: acc) cs)
        acc_cands node.params

let lookup router method_ path =
  if String.length path = 0 || path.[0] <> '/' then No_match
  else begin
    let cands = collect router.root (Path_pattern.split_path path) [] [] in
    let best =
      List.fold_left
        (fun best (t, caps) ->
          if t.method_ <> method_ then best
          else
            match best with
            | Some (bt, _) when bt.seq < t.seq -> best
            | _ -> Some (t, caps))
        None cands
    in
    match best with
    | Some (t, caps) ->
      let params =
        match Params.of_list (List.rev caps) with
        | Ok params -> params
        | Error _ -> assert false
      in
      assert (Params.length params = t.param_count);
      Match (t.value, params)
    | None ->
      match cands with
      | [] -> No_match
      | _ ->
        let allowed =
          cands
          |> List.map (fun (t, _) -> t.method_)
          |> List.sort_uniq compare
        in
        assert (not (List.exists (fun m -> m = method_) allowed));
        Method_not_allowed allowed
  end
