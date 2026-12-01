let is_fatal = function
  | Out_of_memory | Stack_overflow | Sys.Break -> true
  | _ -> false

let default_response () =
  Ax_types.Response.text ~status:Ax_types.Status.internal_error
    "Internal Server Error"

let layer ?on_error () inner ctx =
  match on_error with
  | Some f ->
    (try inner ctx with
     | e ->
       if is_fatal e then raise e
       else f ctx e (Printexc.get_raw_backtrace ()))
  | None ->
    (try inner ctx with
     | e -> if is_fatal e then raise e else default_response ())

let default = layer ()
