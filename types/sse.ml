type event =
  { data : string
  ; event : string option
  ; id : string option
  ; retry_ms : int option
  }

let bad_char c = c = '\r' || c = '\n' || c = '\x00'

let check_field name v =
  if String.exists bad_char v
  then invalid_arg ("Sse.event: " ^ name ^ " must not contain CR, LF, or NUL")
;;

let event ?event ?id ?retry_ms data =
  (match event with
   | Some e -> check_field "event" e
   | None -> ());
  (match id with
   | Some i -> check_field "id" i
   | None -> ());
  (match retry_ms with
   | Some r when r < 0 -> invalid_arg "Sse.event: retry_ms must be >= 0"
   | _ -> ());
  { data; event; id; retry_ms }
;;

let strip_cr line =
  let n = String.length line in
  if n > 0 && line.[n - 1] = '\r' then String.sub line 0 (n - 1) else line
;;

let format ev =
  let b = Buffer.create 64 in
  (match ev.event with
   | Some e -> Buffer.add_string b ("event: " ^ e ^ "\n")
   | None -> ());
  (match ev.id with
   | Some i -> Buffer.add_string b ("id: " ^ i ^ "\n")
   | None -> ());
  (match ev.retry_ms with
   | Some r -> Buffer.add_string b ("retry: " ^ string_of_int r ^ "\n")
   | None -> ());
  List.iter
    (fun line -> Buffer.add_string b ("data: " ^ strip_cr line ^ "\n"))
    (String.split_on_char '\n' ev.data);
  Buffer.add_string b "\n";
  let out = Buffer.contents b in
  let n = String.length out in
  assert (n >= 2 && out.[n - 1] = '\n' && out.[n - 2] = '\n');
  out
;;

let dbg_str = function
  | Some s -> Printf.sprintf "Some %S" s
  | None -> "None"
;;

let to_debug_string ev =
  Printf.sprintf
    "Sse.event ~data:%S ~event:%s ~id:%s ~retry_ms:%s"
    ev.data
    (dbg_str ev.event)
    (dbg_str ev.id)
    (match ev.retry_ms with
     | Some r -> string_of_int r
     | None -> "None")
;;

let pp ppf t = Format.pp_print_string ppf (to_debug_string t)
