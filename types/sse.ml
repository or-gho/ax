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

module Parser = struct
  (* WHATWG SSE stream parser. Lines end in ['\n'], ['\r\n'], or a lone
     ['\r']; [feed] accepts arbitrary chunk boundaries and returns every
     event completed by a blank-line dispatch. Field semantics follow the
     spec: optional single space after [":"], consecutive [data:] lines
     join with ['\n'], [":..."] lines are comments, and a block with no
     [data:] field dispatches nothing. [event]/[id]/[retry_ms] are scoped
     to the dispatched block — the spec's persistent last-event-ID buffer
     is not modeled, so [id] round-trips exactly through [Sse.format]. *)

  type t =
    { mutable pending : Buffer.t
    ; mutable data : Buffer.t
    ; mutable event_name : string option
    ; mutable event_id : string option
    ; mutable retry : int option
    ; mutable has_data : bool
    }

  let create () =
    { pending = Buffer.create 256
    ; data = Buffer.create 256
    ; event_name = None
    ; event_id = None
    ; retry = None
    ; has_data = false
    }
  ;;

  let parse_retry v =
    let n = String.length v in
    if n > 0 && n <= 18 && String.for_all (fun c -> c >= '0' && c <= '9') v
    then (
      match int_of_string_opt v with
      | Some r -> Some r
      | None -> None)
    else None
  ;;

  (* Dispatch the pending block: emits an event iff a [data:] field was
     seen, then always resets the per-block field buffers. *)
  let dispatch_block t k =
    if t.has_data
    then (
      let dlen = Buffer.length t.data in
      assert (dlen >= 1);
      k
        { data = Buffer.sub t.data 0 (dlen - 1)
        ; event = t.event_name
        ; id = t.event_id
        ; retry_ms = t.retry
        };
      Buffer.clear t.data;
      t.has_data <- false);
    t.event_name <- None;
    t.event_id <- None;
    t.retry <- None
  ;;

  let process_line t k line =
    let n = String.length line in
    if n = 0
    then dispatch_block t k
    else if line.[0] = ':'
    then ()
    else (
      let colon =
        try String.index line ':' with
        | Not_found -> -1
      in
      let name, value =
        if colon < 0
        then line, ""
        else (
          let v0 = colon + 1 in
          let vstart = if v0 < n && line.[v0] = ' ' then v0 + 1 else v0 in
          String.sub line 0 colon, String.sub line vstart (n - vstart))
      in
      match name with
      | "data" ->
        Buffer.add_string t.data value;
        Buffer.add_char t.data '\n';
        t.has_data <- true
      | "event" -> t.event_name <- Some value
      | "id" -> if not (String.contains value '\x00') then t.event_id <- Some value
      | "retry" -> t.retry <- parse_retry value
      | _ -> ())
  ;;

  (* Scan the pending buffer line by line, invoking [k] on each
     completed line and returning the number of leading bytes consumed.
     [ls] tracks the start of the current line. With [final], EOF acts
     as a line terminator for a trailing partial line or lone ['\r'];
     otherwise the unprocessed tail (including a possible CRLF split
     across feeds) is kept. *)
  let drain t ~final k =
    let s = Buffer.contents t.pending in
    let n = String.length s in
    let rec go ls i =
      if i >= n
      then
        if final
        then (
          if i > ls then process_line t k (String.sub s ls (i - ls));
          n)
        else ls
      else if s.[i] = '\n'
      then (
        process_line t k (String.sub s ls (i - ls));
        go (i + 1) (i + 1))
      else if s.[i] = '\r'
      then
        if i + 1 >= n
        then
          if final
          then (
            if i > ls then process_line t k (String.sub s ls (i - ls));
            n)
          else ls
        else if s.[i + 1] = '\n'
        then (
          process_line t k (String.sub s ls (i - ls));
          go (i + 2) (i + 2))
        else (
          process_line t k (String.sub s ls (i - ls));
          go (i + 1) (i + 1))
      else go ls (i + 1)
    in
    let c = go 0 0 in
    if c > 0
    then (
      let rest = Buffer.sub t.pending c (Buffer.length t.pending - c) in
      Buffer.clear t.pending;
      Buffer.add_string t.pending rest)
  ;;

  let feed t s =
    Buffer.add_string t.pending s;
    let acc = ref [] in
    drain t ~final:false (fun ev -> acc := ev :: !acc);
    List.rev !acc
  ;;

  let flush t =
    let acc = ref [] in
    drain t ~final:true (fun ev -> acc := ev :: !acc);
    (* EOF also dispatches a trailing block that never saw its blank
       line; field buffers are reset with it. *)
    if t.has_data
    then (
      let dlen = Buffer.length t.data in
      assert (dlen >= 1);
      acc
      := { data = Buffer.sub t.data 0 (dlen - 1)
         ; event = t.event_name
         ; id = t.event_id
         ; retry_ms = t.retry
         }
         :: !acc;
      Buffer.clear t.data;
      t.has_data <- false;
      t.event_name <- None;
      t.event_id <- None;
      t.retry <- None);
    List.rev !acc
  ;;
end
