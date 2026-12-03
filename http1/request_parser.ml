type phase =
  | Line
  | Head
  | Body

type t =
  { limits : Limits.t
  ; mutable line : Buffer.t option
  ; mutable line_cr : bool
  ; mutable phase : phase
  ; mutable method_ : Ax_types.Method.t option
  ; mutable target : Ax_types.Request.Target.t option
  ; mutable version : Ax_types.Version.t option
  ; mutable headers : Ax_types.Headers.t option
  ; mutable head : Header_parser.t option
  ; mutable body : Body_reader.t option
  ; mutable finished : bool
  }

type result =
  | Need_more_bytes of t
  | Request of Ax_types.Request.t * t
  | Error of Ax_types.Error.t

type step =
  | S_need of int
  | S_ok of int
  | S_error of Ax_types.Error.t

let is_token_char c =
  (c >= 'a' && c <= 'z')
  || (c >= 'A' && c <= 'Z')
  || (c >= '0' && c <= '9')
  || String.contains "!#$%&'*+-.^_`|~" c
;;

let token_valid s = String.length s > 0 && String.for_all is_token_char s
let has_ctl s = String.exists (fun c -> Char.code c < 0x20 || Char.code c = 0x7f) s

(* Case-sensitive span compare; bounds established by the caller. *)
let span_eq s pos len lit =
  let n = String.length lit in
  len = n
  && pos + len <= String.length s
  &&
  let rec go i =
    i >= len || (String.unsafe_get s (pos + i) = String.unsafe_get lit i && go (i + 1))
  in
  go 0
;;

(* Case-insensitive compare of [s[pos..pos+len)] against an
   already-lowercase literal; bounds are established by the caller. *)
let span_eq_lower s pos len lit =
  let n = String.length lit in
  len = n
  && pos + len <= String.length s
  &&
  let rec go i =
    i >= len
    ||
    let a = Char.code (String.unsafe_get s (pos + i)) in
    let a = if a >= 65 && a <= 90 then a + 32 else a in
    a = Char.code (String.unsafe_get lit i) && go (i + 1)
  in
  go 0
;;

(* Case-insensitive full-string compare against a lowercase literal. *)
let ci_is name lit =
  let n = String.length name in
  n = String.length lit && span_eq_lower name 0 n lit
;;

let span_has_ctl s pos len =
  let rec go i =
    i < pos + len
    &&
    let c = Char.code (String.unsafe_get s i) in
    (c < 0x20 || c = 0x7f) || go (i + 1)
  in
  go pos
;;

let parse_target s pos len =
  if len = 0 || String.unsafe_get s pos <> '/' || span_has_ctl s pos len
  then None
  else (
    let q =
      try Some (String.index_from s pos '?') with
      | Not_found -> None
    in
    match q with
    | Some i when i < pos + len ->
      let path = String.sub s pos (i - pos) in
      let query = String.sub s (i + 1) (pos + len - i - 1) in
      Some (Ax_types.Request.Target.make ~query path)
    | _ -> Some (Ax_types.Request.Target.make (String.sub s pos len)))
;;

let parse_version_span s pos len =
  if span_eq s pos len "HTTP/1.1"
  then Some Ax_types.Version.Http11
  else if span_eq s pos len "HTTP/1.0"
  then Some Ax_types.Version.Http10
  else None
;;

let malformed message = Stdlib.Error (Ax_types.Error.Malformed_request { message })

let parse_request_line s =
  let n = String.length s in
  let sp1 =
    try String.index s ' ' with
    | Not_found -> -1
  in
  let sp2 =
    if sp1 < 0
    then -1
    else (
      try String.index_from s (sp1 + 1) ' ' with
      | Not_found -> -1)
  in
  if sp1 <= 0 || sp2 <= sp1 + 1 || sp2 >= n - 1 || String.contains_from s (sp2 + 1) ' '
  then malformed "malformed request line"
  else (
    let m = String.sub s 0 sp1 in
    if not (token_valid m)
    then malformed "invalid method token"
    else (
      match
        ( parse_target s (sp1 + 1) (sp2 - sp1 - 1)
        , parse_version_span s (sp2 + 1) (n - sp2 - 1) )
      with
      | Some t, Some v -> Stdlib.Ok (Ax_types.Method.of_string m, t, v)
      | _ -> malformed "malformed request line"))
;;

let parse_content_length v =
  let v = String.trim v in
  if v <> "" && String.for_all (fun c -> c >= '0' && c <= '9') v
  then (
    try Some (int_of_string v) with
    | _ -> None)
  else None
;;

(* Single tail-recursive pass collecting transfer-encoding/content-length
   values in field order; [ci_is] avoids the per-field lowercase copies of
   [Headers.get_all]. Top-level recursion over [Headers.to_list] keeps the
   per-request path free of fold-closure allocation. *)
let rec framing_headers_loop tes cls = function
  | [] -> List.rev tes, List.rev cls
  | (name, value) :: rest ->
    if ci_is name "transfer-encoding"
    then framing_headers_loop (value :: tes) cls rest
    else if ci_is name "content-length"
    then framing_headers_loop tes (value :: cls) rest
    else framing_headers_loop tes cls rest
;;

let framing_headers headers =
  framing_headers_loop [] [] (Ax_types.Headers.to_list headers)
;;

let framing_of headers =
  let tes, cls = framing_headers headers in
  let is_chunked v =
    List.exists
      (fun t -> String.lowercase_ascii (String.trim t) = "chunked")
      (String.split_on_char ',' v)
  in
  let has_chunked = List.exists is_chunked tes in
  if has_chunked && cls <> []
  then
    Stdlib.Error
      (Ax_types.Error.Malformed_request
         { message = "conflicting transfer-encoding and content-length" })
  else if has_chunked
  then Stdlib.Ok Body_reader.Chunked
  else if tes <> []
  then
    Stdlib.Error
      (Ax_types.Error.Malformed_request { message = "unsupported transfer-encoding" })
  else (
    match cls with
    | [] -> Stdlib.Ok Body_reader.None
    | [ v ] ->
      (match parse_content_length v with
       | Some n -> Stdlib.Ok (Body_reader.Content_length n)
       | None ->
         Stdlib.Error
           (Ax_types.Error.Malformed_request { message = "invalid content-length" }))
    | _ ->
      let ns = List.map parse_content_length cls in
      (match ns with
       | Some n :: rest when List.for_all (fun x -> x = Some n) rest ->
         Stdlib.Ok (Body_reader.Content_length n)
       | _ ->
         Stdlib.Error
           (Ax_types.Error.Malformed_request { message = "conflicting content-length" })))
;;

let finish_line st bytes pos =
  match Limits.check_request_line st.limits (Bytes.length bytes) with
  | Some e -> S_error e
  | None ->
    (match parse_request_line (Bytes.unsafe_to_string bytes) with
     | Stdlib.Error e -> S_error e
     | Stdlib.Ok (method_, target_, version_) ->
       st.method_ <- Some method_;
       st.target <- Some target_;
       st.version <- Some version_;
       st.line <- None;
       st.line_cr <- false;
       st.head <- Some (Header_parser.create ~limits:st.limits ());
       st.phase <- Head;
       S_ok pos)
;;

let find_lf buf pos stop =
  let rec go i =
    if i >= stop then -1 else if Bytes.unsafe_get buf i = '\n' then i else go (i + 1)
  in
  (* [pos <= i < stop <= Bytes.length buf] is established by [feed]. *)
  go pos
;;

(* Partial request line already buffered: [line_cr] implies the buffer
   ends with a '\\r' awaiting its '\\n'. *)
let line_step_buffered st lb buf pos stop =
  if st.line_cr
  then
    if pos < stop && Bytes.get buf pos = '\n'
    then (
      let bytes = Buffer.to_bytes lb in
      let bytes = Bytes.sub bytes 0 (Bytes.length bytes - 1) in
      finish_line st bytes (pos + 1))
    else if pos >= stop
    then S_need stop
    else
      S_error (Ax_types.Error.Malformed_request { message = "bare CR in request line" })
  else (
    let j = find_lf buf pos stop in
    if j < 0
    then (
      Buffer.add_subbytes lb buf pos (stop - pos);
      st.line_cr <- stop > pos && Bytes.get buf (stop - 1) = '\r';
      S_need stop)
    else if j = pos
    then
      S_error (Ax_types.Error.Malformed_request { message = "bare LF in request line" })
    else if Bytes.get buf (j - 1) = '\r'
    then (
      Buffer.add_subbytes lb buf pos (j - 1 - pos);
      finish_line st (Buffer.to_bytes lb) (j + 1))
    else
      S_error (Ax_types.Error.Malformed_request { message = "bare LF in request line" }))
;;

(* Fast path: the request line lies entirely inside this slice, so no
   scratch buffer is allocated at all. *)
let line_step_fresh st buf pos stop =
  let j = find_lf buf pos stop in
  if j < 0
  then (
    let lb = Buffer.create 128 in
    Buffer.add_subbytes lb buf pos (stop - pos);
    st.line <- Some lb;
    st.line_cr <- stop > pos && Bytes.get buf (stop - 1) = '\r';
    S_need stop)
  else if j = pos
  then S_error (Ax_types.Error.Malformed_request { message = "bare LF in request line" })
  else if Bytes.get buf (j - 1) = '\r'
  then finish_line st (Bytes.sub buf pos (j - 1 - pos)) (j + 1)
  else S_error (Ax_types.Error.Malformed_request { message = "bare LF in request line" })
;;

let line_step st buf pos stop =
  match st.line with
  | Some lb -> line_step_buffered st lb buf pos stop
  | None -> line_step_fresh st buf pos stop
;;

let create ?limits () =
  { limits = Option.value ~default:Limits.default limits
  ; line = None
  ; line_cr = false
  ; phase = Line
  ; method_ = None
  ; target = None
  ; version = None
  ; headers = None
  ; head = None
  ; body = None
  ; finished = false
  }
;;

let finish_request st body pos off =
  st.finished <- true;
  let req =
    Ax_types.Request.make
      (Option.get st.method_)
      (Option.get st.target)
      (Option.get st.version)
      (Option.get st.headers)
      body
  in
  Request (req, st), pos - off
;;

let feed st ~buf ~off ~len =
  assert (off >= 0 && len >= 0 && off + len <= Bytes.length buf);
  if st.finished
  then Error (Ax_types.Error.Internal { message = "request parser already complete" }), 0
  else (
    let stop = off + len in
    let pos = ref off in
    let rec loop () =
      (* Body phase must run even at end-of-buffer: a zero-length feed can
         complete Content_length 0 / already-buffered chunked bodies. *)
      if !pos >= stop && st.phase <> Body
      then Need_more_bytes st, !pos - off
      else (
        match st.phase with
        | Line ->
          (match line_step st buf !pos stop with
           | S_need p ->
             pos := p;
             loop ()
           | S_ok p ->
             pos := p;
             loop ()
           | S_error e -> Error e, !pos - off)
        | Head ->
          let h = Option.get st.head in
          let res, c = Header_parser.feed h ~buf ~off:!pos ~len:(stop - !pos) in
          pos := !pos + c;
          (match res with
           | Header_parser.Need_more_bytes h' ->
             st.head <- Some h';
             Need_more_bytes st, !pos - off
           | Header_parser.Error e -> Error e, !pos - off
           | Header_parser.Headers (hdrs, hstate) ->
             st.head <- Some hstate;
             st.headers <- Some hdrs;
             (match framing_of hdrs with
              | Stdlib.Error e -> Error e, !pos - off
              | Stdlib.Ok framing ->
                (match framing with
                 | Body_reader.None -> finish_request st Ax_types.Body.empty !pos off
                 | _ ->
                   st.body <- Some (Body_reader.create ~framing ~limits:st.limits ());
                   st.phase <- Body;
                   loop ())))
        | Body ->
          let b = Option.get st.body in
          let res, c = Body_reader.feed b ~buf ~off:!pos ~len:(stop - !pos) in
          pos := !pos + c;
          (match res with
           | Body_reader.Need_more_bytes b' ->
             st.body <- Some b';
             Need_more_bytes st, !pos - off
           | Body_reader.Error e -> Error e, !pos - off
           | Body_reader.Body (body, bstate) ->
             st.body <- Some bstate;
             finish_request st body !pos off))
    in
    loop ())
;;
