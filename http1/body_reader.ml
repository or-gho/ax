type framing =
  | Content_length of int
  | Chunked
  | None

type t = {
  framing : framing;
  limits : Limits.t;
  mutable raw : Buffer.t option;
  mutable finished : bool;
}

type result =
  | Need_more_bytes of t
  | Body of Ax_types.Body.t * t
  | Error of Ax_types.Error.t

exception CNeed
exception CErr of string

type cresult =
  | CNeed
  | CDone of int * int * (int * int) list
  | CErr of string

let parse_chunked b =
  let len = Bytes.length b in
  let rec find_lf pos =
    let rec go i = if i >= len then raise CNeed else if Bytes.get b i = '\n' then i else go (i + 1) in
    go pos
  in
  let rec trailers pos =
    if pos + 1 >= len then raise CNeed
    else if Bytes.get b pos = '\r' && Bytes.get b (pos + 1) = '\n' then pos + 2
    else begin
      let e = find_lf pos in
      if e = pos || Bytes.get b (e - 1) <> '\r' then raise (CErr "bad trailer line")
      else trailers (e + 1)
    end
  in
  let rec loop pos body_len acc =
    if pos >= len then raise CNeed
    else begin
      let eol = find_lf pos in
      if eol = pos || Bytes.get b (eol - 1) <> '\r' then raise (CErr "bad chunk header")
      else begin
        let line_end = eol - 1 in
        let semi = ref pos in
        while !semi < line_end && Bytes.get b !semi <> ';' do incr semi done;
        let hex_end = !semi in
        if hex_end = pos then raise (CErr "empty chunk size")
        else begin
          let size = ref 0 in
          for i = pos to hex_end - 1 do
            let c = Char.code (Bytes.get b i) in
            let d =
              if c >= Char.code '0' && c <= Char.code '9' then c - Char.code '0'
              else if c >= Char.code 'a' && c <= Char.code 'f' then c - Char.code 'a' + 10
              else if c >= Char.code 'A' && c <= Char.code 'F' then c - Char.code 'A' + 10
              else raise (CErr "bad chunk size")
            in
            size := !size * 16 + d
          done;
          let data_start = eol + 1 in
          if !size = 0 then
            let endpos = trailers data_start in
            CDone (endpos, body_len, List.rev acc)
          else begin
            let data_end = data_start + !size in
            if data_end + 2 > len then raise CNeed
            else if Bytes.get b data_end <> '\r' || Bytes.get b (data_end + 1) <> '\n' then
              raise (CErr "missing CRLF after chunk data")
            else loop (data_end + 2) (body_len + !size) ((data_start, !size) :: acc)
          end
        end
      end
    end
  in
  try loop 0 0 [] with CNeed -> CNeed | CErr m -> CErr m

let create ?framing ?limits () =
  let framing = Option.value ~default:None framing in
  (match framing with
   | Content_length n when n < 0 -> invalid_arg "Content_length requires n >= 0"
   | _ -> ());
  { framing; limits = Option.value ~default:Limits.default limits; raw = None; finished = false }

let malformed message = Ax_types.Error.Malformed_request { message }

let ensure_raw st =
  match st.raw with
  | Some b -> b
  | None ->
    let b = Buffer.create 256 in
    st.raw <- Some b;
    b

let feed st ~buf ~off ~len =
  assert (off >= 0 && len >= 0 && off + len <= Bytes.length buf);
  if st.finished then
    (Error (Ax_types.Error.Internal { message = "body reader already complete" }), 0)
  else begin
    let prev = match st.raw with Some b -> Buffer.length b | None -> 0 in
    (match st.framing with
     | None ->
       st.finished <- true;
       (Body (Ax_types.Body.empty, st), 0)
     | Content_length n ->
       (match st.raw, n <= len with
        | None, true ->
          (* Fast path: the entire declared body is inside this slice, so the
             body string is materialized directly with no accumulation
             buffer. *)
          (match Limits.check_body st.limits n (Some n) with
           | Some e -> (Error e, len)
           | None ->
             st.finished <- true;
             (Body (Ax_types.Body.of_bytes (Bytes.sub_string buf off n), st), n))
        | _ ->
          let raw = ensure_raw st in
          Buffer.add_subbytes raw buf off len;
          let have = Buffer.length raw in
          let have_body = min have n in
          (match Limits.check_body st.limits have_body (Some n) with
           | Some e -> (Error e, len)
           | None ->
             if have_body = n then begin
               let bytes = Buffer.to_bytes raw in
               let s = Bytes.sub_string bytes 0 n in
               st.finished <- true;
               (Body (Ax_types.Body.of_bytes s, st), max 0 (n - prev))
             end
             else (Need_more_bytes st, len)))
     | Chunked ->
       let raw = ensure_raw st in
       Buffer.add_subbytes raw buf off len;
       let bytes = Buffer.to_bytes raw in
       match parse_chunked bytes with
       | CNeed -> (Need_more_bytes st, len)
       | CErr message -> (Error (malformed message), len)
       | CDone (endpos, body_len, spans) ->
         (match Limits.check_body st.limits body_len None with
          | Some e -> (Error e, len)
          | None ->
            let out = Buffer.create (max 16 body_len) in
            List.iter (fun (start, size) -> Buffer.add_subbytes out bytes start size) spans;
            st.finished <- true;
            (Body (Ax_types.Body.of_bytes (Buffer.contents out), st), max 0 (endpos - prev))))
  end
