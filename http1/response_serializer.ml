let encode_chunk payload =
  if payload = ""
  then ""
  else (
    let len = String.length payload in
    let hex = Printf.sprintf "%x" len in
    let out = hex ^ "\r\n" ^ payload ^ "\r\n" in
    assert (String.ends_with ~suffix:"\r\n" out);
    assert (String.length out = String.length hex + 2 + len + 2);
    out)
;;

let final_chunk = "0\r\n\r\n"

let chunked_te headers =
  match Ax_types.Headers.get headers "transfer-encoding" with
  | None -> false
  | Some v ->
    List.exists
      (fun t -> String.lowercase_ascii (String.trim t) = "chunked")
      (String.split_on_char ',' v)
;;

let head_string resp headers =
  let status = Ax_types.Response.status resp in
  let code = Ax_types.Status.code status in
  assert (code >= 100 && code <= 599);
  let buf = Buffer.create 256 in
  let version = Ax_types.Version.to_string (Ax_types.Response.version resp) in
  let reason = Ax_types.Status.reason status in
  Buffer.add_string buf (version ^ " " ^ string_of_int code);
  if reason <> "" then Buffer.add_string buf (" " ^ reason);
  Buffer.add_string buf "\r\n";
  Ax_types.Headers.iter
    (fun name value -> Buffer.add_string buf (name ^ ": " ^ value ^ "\r\n"))
    headers;
  Buffer.add_string buf "\r\n";
  let head_len = Buffer.length buf in
  assert (head_len >= 4);
  assert (Buffer.nth buf (head_len - 4) = '\r');
  assert (Buffer.nth buf (head_len - 3) = '\n');
  assert (Buffer.nth buf (head_len - 2) = '\r');
  assert (Buffer.nth buf (head_len - 1) = '\n');
  Buffer.contents buf
;;

let serialize resp =
  let body_t = Ax_types.Response.body resp in
  if Ax_types.Body.is_stream body_t
  then
    Error
      (Ax_types.Error.Internal
         { message = "streaming body requires incremental serialization" })
  else (
    match Ax_types.Body.take body_t with
    | None ->
      Error (Ax_types.Error.Internal { message = "response body already consumed" })
    | Some body ->
      let headers = Ax_types.Response.headers resp in
      let has_cl = Ax_types.Headers.mem headers "content-length" in
      let has_te = Ax_types.Headers.mem headers "transfer-encoding" in
      let headers =
        if (not has_cl) && not has_te
        then (
          match
            Ax_types.Headers.add
              "content-length"
              (string_of_int (String.length body))
              headers
          with
          | Ok h -> h
          | Error _ -> headers)
        else headers
      in
      (* A fixed body under an explicit [Transfer-Encoding: chunked] must be
         framed — emitting raw bytes would produce a corrupt response. *)
      let wire =
        if has_te && chunked_te headers then encode_chunk body ^ final_chunk else body
      in
      Ok (Bytes.of_string (head_string resp headers ^ wire)))
;;

let serialize_into resp ~buf ~off ~len =
  assert (off >= 0 && len >= 0 && off + len <= Bytes.length buf);
  match serialize resp with
  | Error e -> Error e
  | Ok bytes ->
    let n = Bytes.length bytes in
    if n > len
    then Error (Ax_types.Error.Internal { message = "serialize_into buffer too small" })
    else (
      Bytes.blit bytes 0 buf off n;
      Ok n)
;;

let status_allows_body resp =
  let code = Ax_types.Status.code (Ax_types.Response.status resp) in
  not ((code >= 100 && code < 200) || code = 204 || code = 304)
;;

let serialize_stream_headers resp =
  let headers = Ax_types.Response.headers resp in
  let version = Ax_types.Response.version resp in
  let kept =
    Ax_types.Headers.fold
      (fun acc name value ->
         let ln = String.lowercase_ascii name in
         if
           ln = "content-length"
           || ln = "transfer-encoding"
           || (version = Ax_types.Version.Http10 && ln = "connection")
         then acc
         else (name, value) :: acc)
      []
      headers
    |> List.rev
  in
  if not (status_allows_body resp)
  then
    (* 1xx/204/304 forbid a body: emit bare headers with no framing fields.
       [`Close_delimited] is returned only to satisfy the variant; callers
       must not write body bytes for these statuses. *)
    head_string resp (Ax_types.Headers.of_list_exn kept), `Close_delimited
  else (
    match version with
    | Ax_types.Version.Http11 ->
      let h = Ax_types.Headers.of_list_exn (("transfer-encoding", "chunked") :: kept) in
      head_string resp h, `Chunked
    | Ax_types.Version.Http10 ->
      let h = Ax_types.Headers.of_list_exn (("connection", "close") :: kept) in
      head_string resp h, `Close_delimited)
;;
