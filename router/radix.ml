module StringMap = Map.Make (String)

type 'h terminal = {
  seq : int;
  method_ : Ax_types.Method.t;
  value : 'h;
  param_count : int;
}

type 'h node = {
  mutable statics : 'h node StringMap.t;
  mutable params : (string * 'h node) list;
  mutable exact : 'h terminal list;
  mutable wild : 'h terminal list;
}

type 'h t = {
  mutable root : 'h node;
  mutable next_seq : int;
  registered : (Ax_types.Method.t * string, unit) Hashtbl.t;
}

type 'h outcome =
  | Match of 'h * Params.t
  | No_match
  | Method_not_allowed of Ax_types.Method.t list

let new_node () =
  { statics = StringMap.empty; params = []; exact = []; wild = [] }

let create () =
  { root = new_node (); next_seq = 0; registered = Hashtbl.create 16 }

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
  | [] -> node.exact <- { seq; method_; value; param_count } :: node.exact
  | Path_pattern.Wildcard :: rest ->
    assert (rest = []);
    node.wild <- { seq; method_; value; param_count } :: node.wild
  | Path_pattern.Static s :: rest ->
    let child =
      match StringMap.find_opt s node.statics with
      | Some child -> child
      | None ->
        let child = new_node () in
        node.statics <- StringMap.add s child node.statics;
        child
    in
    insert child rest method_ value seq param_count
  | Path_pattern.Param name :: rest ->
    let child =
      match List.find_opt (fun (n, _) -> n = name) node.params with
      | Some (_, child) -> child
      | None ->
        let child = new_node () in
        node.params <- (name, child) :: node.params;
        child
    in
    insert child rest method_ value seq param_count

let add router method_ source value =
  match Path_pattern.compile source with
  | Error e -> Error e
  | Ok pattern ->
    if Hashtbl.mem router.registered (method_, source) then Error "duplicate route"
    else begin
      let segs = Path_pattern.segments pattern in
      let names = param_names segs in
      assert
        (List.length names = List.length (List.sort_uniq compare names));
      assert (wildcard_last segs);
      let seq = router.next_seq in
      router.next_seq <- seq + 1;
      insert router.root segs method_ value seq (List.length names);
      Hashtbl.replace router.registered (method_, source) ();
      Ok router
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
        (* Unreachable: [Path_pattern.compile] rejects duplicate parameter
           names, so the captured (name, value) pairs are unique. *)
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
