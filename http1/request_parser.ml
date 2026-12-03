type phase = Line | Head | Body

type t = {
  limits : Limits.t;
  mutable line : Buffer.t option;
  mutable line_cr : bool;
  mutable phase : phase;
  mutable method_ : Ax_types.Method.t option;
  mutable target : Ax_types.Request.Target.t option;
  mutable version : Ax_types.Version.t option;
  mutable headers : Ax_types.Headers.t option;
  mutable head : Header_parser.t option;
  mutable body : Body_reader.t option;
  mutable finished : bool;
}

type result =
  | Need_more_bytes of t
  | Request of Ax_types.Request.t * t
  | Error of Ax_types.Error.t

type step = S_need of int | S_ok of int | S_error of Ax_types.Error.t

(* Byte-level token predicate, identical to the string version it replaces. *)
let[@inline] [@zero_alloc] token_code_ok c =
  (c >= 97 && c <= 122) || (c >= 65 && c <= 90) || (c >= 48 && c <= 57)
  || c = 33 || c = 35 || c = 36 || c = 37 || c = 38 || c = 39 || c = 42
  || c = 43 || c = 45 || c = 46 || c = 94 || c = 95 || c = 96 || c = 124
  || c = 126

let[@inline] [@zero_alloc] token_valid_bytes b off len =
  assert (off >= 0 && len >= 0 && off + len <= Bytes.length b);
  if len <= 0 then false
  else begin
    let mutable i = 0 in
    while i < len && token_code_ok (Char.code (Bytes.unsafe_get b (off + i))) do
      i <- i + 1
    done;
    i = len
  end

let[@inline] [@zero_alloc] has_ctl_bytes b off len =
  let stop = off + len in
  let mutable i = off in
  let mutable found = false in
  while (not found) && i < stop do
    let c = Char.code (Bytes.unsafe_get b i) in
    if c < 0x20 || c = 0x7f then found <- true else i <- i + 1
  done;
  found

(* Top-level byte scanners: a [let rec] inside a function body would allocate
   a fresh closure on every call, so all hot-path recursion lives here. *)
let rec find_byte b i stop c =
  if i >= stop then -1
  else if Bytes.unsafe_get b i = c then i
  else find_byte b (i + 1) stop c

let[@inline] [@zero_alloc] eq_lit b off len s =
  if String.length s <> len then false
  else begin
    let mutable i = 0 in
    while i < len && Bytes.unsafe_get b (off + i) = s.[i] do
      i <- i + 1
    done;
    i = len
  end

(* Classifies a validated method token without allocating for the standard
   methods; [Custom] materializes the token string exactly once. *)
let method_of_bytes b off len =
  if eq_lit b off len "GET" then Ax_types.Method.Get
  else if eq_lit b off len "POST" then Ax_types.Method.Post
  else if eq_lit b off len "PUT" then Ax_types.Method.Put
  else if eq_lit b off len "DELETE" then Ax_types.Method.Delete
  else if eq_lit b off len "PATCH" then Ax_types.Method.Patch
  else if eq_lit b off len "HEAD" then Ax_types.Method.Head
  else if eq_lit b off len "OPTIONS" then Ax_types.Method.Options
  else if eq_lit b off len "CONNECT" then Ax_types.Method.Connect
  else if eq_lit b off len "TRACE" then Ax_types.Method.Trace
  else Ax_types.Method.custom (Bytes.sub_string b off len)

(* Parses [b[off..off+len)) as an origin-form target into a lazily
   materialized span target. Mirrors the previous string implementation:
   leading ["/"], no control octets, first ["?"] splits path/query. *)
let parse_target_bytes b off len =
  assert (off >= 0 && len >= 0 && off + len <= Bytes.length b);
  if len = 0 || Bytes.unsafe_get b off <> '/' || has_ctl_bytes b off len then None
  else begin
    let stop = off + len in
    let q = find_byte b off stop '?' in
    if q < 0 then
      if off + len <= 32767 then Some (Ax_types.Request.Target.of_bytes b off len off 0)
      else Some
             (Ax_types.Request.Target.make
                (Bytes.sub_string b off len))
    else begin
      let plen = q - off in
      let qoff = q + 1 in
      let qlen = stop - qoff in
      if plen = 0 || Bytes.unsafe_get b off <> '/' then None
      else if off + len <= 32767 then
        Some (Ax_types.Request.Target.of_bytes b off plen qoff qlen)
      else
        Some
          (Ax_types.Request.Target.make
             (Bytes.sub_string b off plen)
             ~query:(Bytes.sub_string b qoff qlen))
    end
  end

let parse_version_bytes b off len =
  if eq_lit b off len "HTTP/1.1" then Some Ax_types.Version.Http11
  else if eq_lit b off len "HTTP/1.0" then Some Ax_types.Version.Http10
  else None

let malformed msg = Stdlib.Error (Ax_types.Error.Malformed_request { message = msg })

(* Parses [b[off..off+len)) as a request line with zero intermediate
   strings: exactly two spaces yield non-empty method/target/version spans.
   Error precedence matches the previous split_on_char implementation. *)
let parse_request_line b off len =
  assert (off >= 0 && len >= 0 && off + len <= Bytes.length b);
  let stop = off + len in
  let i1 = find_byte b off stop ' ' in
  if i1 < 0 then malformed "malformed request line"
  else begin
    let i2 = find_byte b (i1 + 1) stop ' ' in
    if i2 < 0 then malformed "malformed request line"
    else begin
      let i3 = find_byte b (i2 + 1) stop ' ' in
      if i3 >= 0 then malformed "malformed request line"
      else begin
        let mlen = i1 - off and tlen = i2 - i1 - 1 and vlen = stop - i2 - 1 in
        if mlen <= 0 || tlen <= 0 || vlen <= 0 then malformed "malformed request line"
        else if not (token_valid_bytes b off mlen) then malformed "invalid method token"
        else
          let meth = method_of_bytes b off mlen in
          (match parse_target_bytes b (i1 + 1) tlen, parse_version_bytes b (i2 + 1) vlen with
           | Some t, Some v -> Stdlib.Ok (meth, t, v)
           | _ -> malformed "malformed request line")
      end
    end
  end

let digit_char c = c >= '0' && c <= '9'

let parse_content_length v =
  let v = String.trim v in
  if v <> "" && String.for_all digit_char v then
    (try Some (int_of_string v) with _ -> None)
  else None

(* Two top-level tail-recursive passes over [Headers.fields] collecting
   transfer-encoding/content-length values in field order. Splitting the
   upstream single-pass tuple return avoids a 3-word pair allocation on
   every request; [field_name_eq] never materializes span-backed names
   and [field_value] allocates only for matching fields. *)
let rec collect_framing_values name acc = function
  | [] -> List.rev acc
  | field :: rest ->
    if Ax_types.Headers.field_name_eq field name
    then collect_framing_values name (Ax_types.Headers.field_value field :: acc) rest
    else collect_framing_values name acc rest

let chunked_token t = String.lowercase_ascii (String.trim t) = "chunked"

let is_chunked_value v =
  List.exists chunked_token (String.split_on_char ',' v)

let framing_of headers =
  let fields = Ax_types.Headers.fields headers in
  let tes = collect_framing_values "transfer-encoding" [] fields in
  let cls = collect_framing_values "content-length" [] fields in
  let has_chunked = List.exists is_chunked_value tes in
  if has_chunked && cls <> [] then
    Stdlib.Error (Ax_types.Error.Malformed_request { message = "conflicting transfer-encoding and content-length" })
  else if has_chunked then Stdlib.Ok Body_reader.Chunked
  else if tes <> [] then
    Stdlib.Error (Ax_types.Error.Malformed_request { message = "unsupported transfer-encoding" })
  else
    match cls with
    | [] -> Stdlib.Ok Body_reader.None
    | [v] -> (
      match parse_content_length v with
      | Some n -> Stdlib.Ok (Body_reader.Content_length n)
      | None -> Stdlib.Error (Ax_types.Error.Malformed_request { message = "invalid content-length" }))
    | _ ->
      let ns = List.map parse_content_length cls in
      (match ns with
       | Some n :: rest when List.for_all (fun x -> x = Some n) rest ->
         Stdlib.Ok (Body_reader.Content_length n)
       | _ -> Stdlib.Error (Ax_types.Error.Malformed_request { message = "conflicting content-length" }))

let finish_line st b blen next =
  (match Limits.check_request_line st.limits blen with
   | Some e -> S_error e
   | None ->
     match parse_request_line b 0 blen with
     | Stdlib.Error e -> S_error e
     | Stdlib.Ok (method_, target_, version_) ->
       st.method_ <- Some method_;
       st.target <- Some target_;
       st.version <- Some version_;
       st.line <- None;
       st.line_cr <- false;
       st.head <- Some (Header_parser.create ~limits:st.limits ());
       st.phase <- Head;
       S_ok next)

let ensure_line st =
  match st.line with
  | Some b -> b
  | None ->
    let b = Buffer.create 64 in
    st.line <- Some b;
    b

let line_pending st =
  match st.line with
  | Some b -> Buffer.length b > 0
  | None -> false

let line_step st buf pos stop =
  assert (pos >= 0 && stop >= pos && stop <= Bytes.length buf);
  if st.line_cr then
    if pos < stop && Bytes.unsafe_get buf pos = '\n' then begin
      let lb = ensure_line st in
      let bytes = Buffer.to_bytes lb in
      finish_line st bytes (Bytes.length bytes - 1) (pos + 1)
    end
    else if pos >= stop then S_need stop
    else S_error (Ax_types.Error.Malformed_request { message = "bare CR in request line" })
  else begin
    let j = find_byte buf pos stop '\n' in
    if j < 0 then begin
      let lb = ensure_line st in
      Buffer.add_subbytes lb buf pos (stop - pos);
      st.line_cr <- stop > pos && Bytes.unsafe_get buf (stop - 1) = '\r';
      S_need stop
    end
    else if j = pos then S_error (Ax_types.Error.Malformed_request { message = "bare LF in request line" })
    else if Bytes.unsafe_get buf (j - 1) = '\r' then begin
      if line_pending st then begin
        let lb = ensure_line st in
        Buffer.add_subbytes lb buf pos (j - 1 - pos);
        let bytes = Buffer.to_bytes lb in
        finish_line st bytes (Bytes.length bytes) (j + 1)
      end
      else begin
        (* Fast path: the whole request line is inside this slice. Copy it
           once so target spans point into parser-owned bytes, never into
           the caller's buffer. *)
        let bytes = Bytes.sub buf pos (j - 1 - pos) in
        finish_line st bytes (Bytes.length bytes) (j + 1)
      end
    end
    else S_error (Ax_types.Error.Malformed_request { message = "bare LF in request line" })
  end

let create ?limits () =
  {
    limits = Option.value ~default:Limits.default limits;
    line = None;
    line_cr = false;
    phase = Line;
    method_ = None;
    target = None;
    version = None;
    headers = None;
    head = None;
    body = None;
    finished = false;
  }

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
  (Request (req, st), pos - off)

let rec feed_loop st buf off stop pos =
  (* Body phase must run even at end-of-buffer: a zero-length feed can
     complete Content_length 0 / already-buffered chunked bodies. *)
  if !pos >= stop && st.phase <> Body then (Need_more_bytes st, !pos - off)
  else
    match st.phase with
    | Line -> (
      match line_step st buf !pos stop with
      | S_need p -> pos := p; feed_loop st buf off stop pos
      | S_ok p -> pos := p; feed_loop st buf off stop pos
      | S_error e -> (Error e, !pos - off))
    | Head ->
      let h = Option.get st.head in
      let res, c = Header_parser.feed h ~buf ~off:!pos ~len:(stop - !pos) in
      pos := !pos + c;
      (match res with
       | Header_parser.Need_more_bytes h' ->
         st.head <- Some h';
         (Need_more_bytes st, !pos - off)
       | Header_parser.Error e -> (Error e, !pos - off)
       | Header_parser.Headers (hdrs, hstate) ->
         st.head <- Some hstate;
         st.headers <- Some hdrs;
         (match framing_of hdrs with
          | Stdlib.Error e -> (Error e, !pos - off)
          | Stdlib.Ok framing ->
            (match framing with
             | Body_reader.None -> finish_request st Ax_types.Body.empty !pos off
             | _ ->
               st.body <- Some (Body_reader.create ~framing ~limits:st.limits ());
               st.phase <- Body;
               feed_loop st buf off stop pos)))
    | Body ->
      let b = Option.get st.body in
      let res, c = Body_reader.feed b ~buf ~off:!pos ~len:(stop - !pos) in
      pos := !pos + c;
      (match res with
       | Body_reader.Need_more_bytes b' ->
         st.body <- Some b';
         (Need_more_bytes st, !pos - off)
       | Body_reader.Error e -> (Error e, !pos - off)
       | Body_reader.Body (body, bstate) ->
         st.body <- Some bstate;
         finish_request st body !pos off)

let[@zero_alloc] reset st =
  st.line <- None;
  st.line_cr <- false;
  st.phase <- Line;
  st.method_ <- None;
  st.target <- None;
  st.version <- None;
  st.headers <- None;
  st.head <- None;
  st.body <- None;
  st.finished <- false

let feed st ~buf ~off ~len =
  assert (off >= 0 && len >= 0 && off + len <= Bytes.length buf);
  if st.finished then
    (Error (Ax_types.Error.Internal { message = "request parser already complete" }), 0)
  else feed_loop st buf off (off + len) (ref off)
