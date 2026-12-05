type 'h terminal =
  { seq : int
  ; method_ : Ax_types.Method.t
  ; value : 'h
  ; param_count : int
  }

type 'h node =
  { statics : (string * 'h node) list
  ; params : (string * 'h node) list
  ; exact : 'h terminal list
  ; wild : 'h terminal list
  }

type 'h t =
  { root : 'h node
  ; next_seq : int
  ; registered : (Ax_types.Method.t * string) list
  ; has_dynamic : bool
  }

type 'h outcome =
  | Match of 'h * Params.t
  | No_match
  | Method_not_allowed of Ax_types.Method.t list

let new_node () = { statics = []; params = []; exact = []; wild = [] }
let create () = { root = new_node (); next_seq = 0; registered = []; has_dynamic = false }

let segment_is_dynamic = function
  | Path_pattern.Static _ -> false
  | Path_pattern.Param _ | Path_pattern.Wildcard -> true
;;

let param_names segs =
  List.filter_map
    (function
      | Path_pattern.Param name -> Some name
      | _ -> None)
    segs
;;

let rec find_child labels key =
  match labels with
  | [] -> None
  | (k, child) :: rest -> if k = key then Some child else find_child rest key
;;

let rec put_child labels key child =
  match labels with
  | [] -> [ key, child ]
  | (k, c) :: rest ->
    if k = key then (k, child) :: rest else (k, c) :: put_child rest key child
;;

let rec insert node segs method_ value seq param_count =
  match segs with
  | [] -> { node with exact = { seq; method_; value; param_count } :: node.exact }
  | Path_pattern.Wildcard :: _ ->
    { node with wild = { seq; method_; value; param_count } :: node.wild }
  | Path_pattern.Static s :: rest ->
    let child =
      match find_child node.statics s with
      | Some child -> child
      | None -> new_node ()
    in
    let child = insert child rest method_ value seq param_count in
    { node with statics = put_child node.statics s child }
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
      | Some _ -> List.map (fun (n, c) -> if n = name then n, child else n, c) node.params
      | None -> (name, child) :: node.params
    in
    { node with params }
;;

let add router method_ source value =
  match Path_pattern.compile source with
  | Error e -> Error e
  | Ok pattern ->
    if List.exists (fun (m, s) -> m = method_ && s = source) router.registered
    then Error "duplicate route"
    else (
      let segs = Path_pattern.segments pattern in
      let root =
        insert
          router.root
          segs
          method_
          value
          router.next_seq
          (List.length (param_names segs))
      in
      Ok
        { root
        ; next_seq = router.next_seq + 1
        ; registered = (method_, source) :: router.registered
        ; has_dynamic = router.has_dynamic || List.exists segment_is_dynamic segs
        })
;;

(* Allocation-free slice equality: [path[pos..pos+len)] vs [key].
   Callers establish [pos + len <= String.length path] and
   [len = String.length key] before calling. *)
let[@zero_alloc] rec slice_eq path pos len key k =
  k >= len
  || (String.unsafe_get path (pos + k) = String.unsafe_get key k
      && slice_eq path pos len key (k + 1))
;;

(* Static edge lookup over the label list: byte-exact, case-sensitive,
   no substring allocation. Fan-out per node is small, so a linear scan
   beats materializing the segment. *)
let rec find_static labels path pos len =
  match labels with
  | [] -> None
  | (key, child) :: rest ->
    if String.length key = len && slice_eq path pos len key 0
    then Some child
    else find_static rest path pos len
;;

(* Cursor scan equivalent to [Path_pattern.split_path]: segments are the
   spans between ["/"] separators starting at index 1, including empty
   spans for ["//"], a trailing [""] for "/a/", and [""] for "/".
   [pos > n] ends iteration, matching the old list producer exactly.
   Manual recursion replaces [List.fold_left] so no closure is allocated
   per trie node visited. *)
let rec add_terms terms acc cs =
  match terms with
  | [] -> cs
  | t :: rest -> add_terms rest acc ((t, acc) :: cs)
;;

let rec collect node path n pos acc acc_cands =
  let acc_cands = add_terms node.wild acc acc_cands in
  if pos > n
  then add_terms node.exact acc acc_cands
  else (
    let j =
      try String.index_from path pos '/' with
      | Not_found -> n
    in
    let len = j - pos in
    let next = j + 1 in
    let acc_cands =
      match find_static node.statics path pos len with
      | Some child -> collect child path n next acc acc_cands
      | None -> acc_cands
    in
    if len = 0
    then acc_cands
    else collect_params node.params path n next pos len acc acc_cands)

and collect_params params path n next pos len acc cs =
  match params with
  | [] -> cs
  | (name, child) :: rest ->
    collect_params
      rest
      path
      n
      next
      pos
      len
      acc
      (collect child path n next ((name, pos, len) :: acc) cs)
;;

(* Materializes capture triples into (name, value) pairs in route order
   (captures accumulate deepest-first, so the result is already
   shallowest-first — no intermediate [List.rev]). *)
let rec materialize path caps acc =
  match caps with
  | [] -> acc
  | (name, pos, len) :: rest ->
    materialize path rest ((name, String.sub path pos len) :: acc)
;;

let rec pick_best method_ best cands =
  match cands with
  | [] -> best
  | (t, caps) :: rest ->
    let best =
      if t.method_ <> method_
      then best
      else (
        match best with
        | Some (bt, _) when bt.seq < t.seq -> best
        | _ -> Some (t, caps))
    in
    pick_best method_ best rest
;;

(* Fast path for routers whose entire route table is static. It walks only
   [statics] and returns the winning terminal directly, so a zero-parameter
   route never builds a candidate list or an empty [Params.t]. *)
let rec pick_exact method_ best = function
  | [] -> best
  | t :: rest ->
    let best =
      if t.method_ <> method_
      then best
      else (
        match best with
        | Some bt when bt.seq < t.seq -> best
        | _ -> Some t)
    in
    pick_exact method_ best rest
;;

let rec static_walk node path n pos =
  if pos > n
  then Some node
  else (
    let j =
      try String.index_from path pos '/' with
      | Not_found -> n
    in
    match find_static node.statics path pos (j - pos) with
    | Some child -> static_walk child path n (j + 1)
    | None -> None)
;;

let terminal_methods terminals =
  List.sort_uniq compare (List.map (fun t -> t.method_) terminals)
;;

let lookup_static router method_ path n =
  match static_walk router.root path n 1 with
  | None -> No_match
  | Some node ->
    (match pick_exact method_ None node.exact with
     | Some t ->
       (* Static routes carry no captures by construction. *)
       assert (t.param_count = 0);
       Match (t.value, Params.empty)
     | None ->
       if node.exact = []
       then No_match
       else Method_not_allowed (terminal_methods node.exact))
;;

let lookup router method_ path =
  if String.length path = 0 || path.[0] <> '/'
  then No_match
  else (
    let n = String.length path in
    if not router.has_dynamic
    then lookup_static router method_ path n
    else (
      let cands = collect router.root path n 1 [] [] in
      let best = pick_best method_ None cands in
      match best with
      | Some (t, caps) ->
        let params =
          match caps with
          | [] -> Params.empty
          | _ ->
            (match Params.of_list (materialize path caps []) with
             | Ok params -> params
             (* Unreachable: [Path_pattern.compile] rejects duplicate parameter
                names, so the captured (name, value) pairs are unique. *)
             | Error _ -> assert false)
        in
        assert (Params.length params = t.param_count);
        Match (t.value, params)
      | None ->
        (match cands with
         | [] -> No_match
         | _ ->
           let allowed =
             cands |> List.map (fun (t, _) -> t.method_) |> List.sort_uniq compare
           in
           Method_not_allowed allowed)))
;;
