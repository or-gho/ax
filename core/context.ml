type 'a key = { stamp : int; name : string; coerce : Obj.t -> 'a }

let next_stamp = Atomic.make 0

let create_key name =
  (* [fetch_and_add] returns the pre-increment value; stamps start at 1.
     Atomic so [create_key] is data-race-free across worker domains. *)
  let stamp = Atomic.fetch_and_add next_stamp 1 + 1 in
  (* Safe: each stamp is globally unique, so a key's 'a is fixed at creation
     and no other key can ever read or write this slot. *)
  { stamp; name; coerce = (fun x -> Obj.magic x) }

type t = {
  request : Ax_types.Request.t;
  params : Router.Params.t;
  state : (int * Obj.t) list;
}

let create request params = { request; params; state = [] }

let request t = t.request

let header t name =
  Ax_types.Headers.get (Ax_types.Request.headers t.request) name

let param t name = Router.Params.get t.params name

let params t = Router.Params.to_list t.params

let get t key =
  match List.assoc_opt key.stamp t.state with
  | Some value -> Some (key.coerce value)
  | None -> None

let set t key value =
  let state = List.remove_assoc key.stamp t.state in
  { t with state = (key.stamp, Obj.magic value) :: state }

let assert_valid t =
  match t.state with
  | [] -> ()
  | _ ->
    let stamps = List.map fst t.state in
    assert (List.for_all (fun s -> s > 0) stamps);
    assert (List.length stamps = List.length (List.sort_uniq compare stamps))
