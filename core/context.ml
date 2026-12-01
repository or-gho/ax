type _ witness = ..
type entry = Entry : 'a witness * 'a -> entry

type 'a key =
  { stamp : int
  ; name : string
  ; witness : 'a witness
  ; extract : entry -> 'a option
  }

let next_stamp = Atomic.make 0

let create_key (type a) (name : string) : a key =
  let module M = struct
    type _ witness += Key : a witness
  end
  in
  (* [fetch_and_add] returns the pre-increment value; stamps start at 1.
     Atomic so [create_key] is data-race-free across worker domains. *)
  let stamp = Atomic.fetch_and_add next_stamp 1 + 1 in
  let witness = M.Key in
  (* The existential [entry] hides its type; matching on this key's private
     [M.Key] witness refines it back to [a], so no coercion is ever needed. *)
  let extract : entry -> a option = function
    | Entry (M.Key, v) -> Some v
    | Entry _ -> None
  in
  { stamp; name; witness; extract }
;;

type t =
  { request : Ax_types.Request.t
  ; params : Ax_router.Params.t
  ; state : (int * entry) list
  }

let create request params = { request; params; state = [] }
let request t = t.request
let header t name = Ax_types.Headers.get (Ax_types.Request.headers t.request) name
let param t name = Ax_router.Params.get t.params name
let params t = Ax_router.Params.to_list t.params
let key_name key = key.name

let get t key =
  match List.assoc_opt key.stamp t.state with
  | Some entry -> key.extract entry
  | None -> None
;;

let set t key value =
  let state = List.remove_assoc key.stamp t.state in
  { t with state = (key.stamp, Entry (key.witness, value)) :: state }
;;

let assert_valid t =
  match t.state with
  | [] -> ()
  | _ ->
    let stamps = List.map fst t.state in
    assert (List.for_all (fun s -> s > 0) stamps);
    assert (List.length stamps = List.length (List.sort_uniq compare stamps))
;;
