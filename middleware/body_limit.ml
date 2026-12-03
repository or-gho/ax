let default_reject _ctx =
  Ax_types.Response.text ~status:Ax_types.Status.payload_too_large "Payload Too Large"
;;

(* Declared [Content-Length] as a non-negative int; non-numeric or negative
   values are ignored (the materialized-body check still applies). *)
let content_length req =
  match Ax_types.Headers.get (Ax_types.Request.headers req) "content-length" with
  | None -> None
  | Some v ->
    (match int_of_string_opt (String.trim v) with
     | Some n when n >= 0 -> Some n
     | _ -> None)
;;

let make ?(on_reject = default_reject) max_bytes =
  if max_bytes < 0 then invalid_arg "Body_limit.make: max_bytes must be >= 0";
  fun inner ctx ->
    let req = Ax_core.Context.request ctx in
    let declared_over =
      match content_length req with
      | Some n -> n > max_bytes
      | None -> false
    in
    let actual_over = Ax_types.Body.length (Ax_types.Request.body req) > max_bytes in
    if declared_over || actual_over then on_reject ctx else inner ctx
;;
