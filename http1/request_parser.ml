type phase =
  | Line
  | Head
  | Body

type t =
  { limits : Limits.t
  ; mutable line : Buffer.t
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

let parse_target t =
  if String.length t = 0 || t.[0] <> '/' || has_ctl t
  then None
  else (
    match String.index_opt t '?' with
    | None -> Some (Ax_types.Request.Target.make t)
    | Some i ->
      let path = String.sub t 0 i in
      let query = String.sub t (i + 1) (String.length t - i - 1) in
      if String.length path = 0 || path.[0] <> '/'
      then None
      else Some (Ax_types.Request.Target.make ~query path))
;;

let parse_version = function
  | "HTTP/1.1" -> Some Ax_types.Version.Http11
  | "HTTP/1.0" -> Some Ax_types.Version.Http10
  | _ -> None
;;

let parse_request_line s =
  match String.split_on_char ' ' s with
  | [ m; target; version ] when m <> "" && target <> "" && version <> "" ->
    if not (token_valid m)
    then
      Stdlib.Error (Ax_types.Error.Malformed_request { message = "invalid method token" })
    else (
      let meth = Ax_types.Method.of_string m in
      match parse_target target, parse_version version with
      | Some t, Some v -> Stdlib.Ok (meth, t, v)
      | _ ->
        Stdlib.Error
          (Ax_types.Error.Malformed_request { message = "malformed request line" }))
  | _ ->
    Stdlib.Error (Ax_types.Error.Malformed_request { message = "malformed request line" })
;;

let parse_content_length v =
  let v = String.trim v in
  if v <> "" && String.for_all (fun c -> c >= '0' && c <= '9') v
  then (
    try Some (int_of_string v) with
    | _ -> None)
  else None
;;

let framing_of headers =
  let tes = Ax_types.Headers.get_all headers "transfer-encoding" in
  let cls = Ax_types.Headers.get_all headers "content-length" in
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
    (match parse_request_line (Bytes.to_string bytes) with
     | Stdlib.Error e -> S_error e
     | Stdlib.Ok (method_, target_, version_) ->
       st.method_ <- Some method_;
       st.target <- Some target_;
       st.version <- Some version_;
       Buffer.clear st.line;
       st.line_cr <- false;
       st.head <- Some (Header_parser.create ~limits:st.limits ());
       st.phase <- Head;
       S_ok pos)
;;

let line_step st buf pos stop =
  if st.line_cr
  then
    if pos < stop && Bytes.get buf pos = '\n'
    then (
      let bytes = Buffer.to_bytes st.line in
      let bytes = Bytes.sub bytes 0 (Bytes.length bytes - 1) in
      finish_line st bytes (pos + 1))
    else if pos >= stop
    then S_need stop
    else
      S_error (Ax_types.Error.Malformed_request { message = "bare CR in request line" })
  else (
    let rec find i =
      if i >= stop then -1 else if Bytes.get buf i = '\n' then i else find (i + 1)
    in
    let j = find pos in
    if j < 0
    then (
      Buffer.add_subbytes st.line buf pos (stop - pos);
      st.line_cr <- stop > pos && Bytes.get buf (stop - 1) = '\r';
      S_need stop)
    else if j = pos
    then
      S_error (Ax_types.Error.Malformed_request { message = "bare LF in request line" })
    else if Bytes.get buf (j - 1) = '\r'
    then (
      Buffer.add_subbytes st.line buf pos (j - 1 - pos);
      finish_line st (Buffer.to_bytes st.line) (j + 1))
    else
      S_error (Ax_types.Error.Malformed_request { message = "bare LF in request line" }))
;;

let create ?limits () =
  { limits = Option.value ~default:Limits.default limits
  ; line = Buffer.create 128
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
