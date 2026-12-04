type _ witness = ..
type entry = Entry : int * 'a witness * 'a -> entry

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
    | Entry (_, M.Key, v) -> Some v
    | Entry _ -> None
  in
  { stamp; name; witness; extract }
;;

type t =
  { request : Ax_types.Request.t
  ; params : Ax_router.Params.t
  ; state : entry list
  }

(* [state = []] is the shared empty list: [create] allocates no witness
   map or association list. Storage appears only on the first [set], i.e.
   when middleware actually attaches a key. *)
let create request params = { request; params; state = [] }
let request t = t.request
let header t name = Ax_types.Headers.get (Ax_types.Request.headers t.request) name
let param t name = Ax_router.Params.get t.params name
let params t = Ax_router.Params.to_list t.params
let key_name key = key.name

let rec find_entry stamp = function
  | [] -> None
  | (Entry (s, _, _) as entry) :: rest ->
    if s = stamp then Some entry else find_entry stamp rest
;;

let get t key =
  match find_entry key.stamp t.state with
  | Some entry -> key.extract entry
  | None -> None
;;

(* Precondition: [t.state] contains at most one entry per stamp (maintained
   by [set] and asserted by [assert_valid]). *)
let rec remove_entry stamp = function
  | [] -> []
  | (Entry (s, _, _) as entry) :: rest ->
    if s = stamp then rest else entry :: remove_entry stamp rest
;;

let set t key value =
  let state = remove_entry key.stamp t.state in
  { t with state = Entry (key.stamp, key.witness, value) :: state }
;;

let rec collect_stamps acc = function
  | [] -> acc
  | Entry (s, _, _) :: rest -> collect_stamps (s :: acc) rest
;;

let assert_valid t =
  match t.state with
  | [] -> ()
  | _ ->
    let stamps = collect_stamps [] t.state in
    assert (List.for_all (fun s -> s > 0) stamps);
    assert (List.length stamps = List.length (List.sort_uniq compare stamps))
;;
