(* [(0.0ms)]..[(9.9ms)] rendered once: the common case becomes an array
   lookup instead of float formatting and string concatenation. *)
let ms_fragments =
  Array.init 100 (fun i ->
      "(" ^ string_of_int (i / 10) ^ "." ^ string_of_int (i mod 10) ^ "ms)")

let ms_fragment tenths =
  if tenths >= 0 && tenths < 100 then ms_fragments.(tenths)
  else
    "(" ^ string_of_int (tenths / 10) ^ "." ^ string_of_int (tenths mod 10)
    ^ "ms)"

let make ?(sink : string -> unit = print_endline) () =
  fun inner ctx ->
    let req = Core.Context.request ctx in
    let target = Ax_types.Request.target req in
    let query = Ax_types.Request.Target.query target in
    let path =
      Ax_types.Request.Target.path target
      ^ (if query = "" then "" else "?" ^ query)
    in
    let t0 = Unix.gettimeofday () in
    let resp = inner ctx in
    let elapsed_ms = (Unix.gettimeofday () -. t0) *. 1000.0 in
    (* [%.1f]-equivalent rendering without [Printf.sprintf]: tenths of a
       millisecond as plain ints (elapsed is never negative). *)
    let tenths = int_of_float (elapsed_ms *. 10. +. 0.5) in
    let line =
      Ax_types.Method.to_string (Ax_types.Request.method_ req)
      ^ " " ^ path ^ " -> "
      ^ string_of_int (Ax_types.Status.code (Ax_types.Response.status resp))
      ^ " " ^ ms_fragment tenths
    in
    (try sink line with _ -> ());
    resp
