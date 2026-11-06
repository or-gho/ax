let serialize resp =
  let status = Ax_types.Response.status resp in
  let code = Ax_types.Status.code status in
  assert (code >= 100 && code <= 599);
  match Ax_types.Body.take (Ax_types.Response.body resp) with
  | None -> Error (Ax_types.Error.Internal { message = "response body already consumed" })
  | Some body ->
  let buf = Buffer.create 256 in
  let version = Ax_types.Version.to_string (Ax_types.Response.version resp) in
  let reason = Ax_types.Status.reason status in
  Buffer.add_string buf (version ^ " " ^ string_of_int code);
  if reason <> "" then Buffer.add_string buf (" " ^ reason);
  Buffer.add_string buf "\r\n";
  let headers = Ax_types.Response.headers resp in
  let has_cl = Ax_types.Headers.mem headers "content-length" in
  let has_te = Ax_types.Headers.mem headers "transfer-encoding" in
  Ax_types.Headers.iter
    (fun name value -> Buffer.add_string buf (name ^ ": " ^ value ^ "\r\n"))
    headers;
  if (not has_cl) && (not has_te) then
    Buffer.add_string buf ("content-length: " ^ string_of_int (String.length body) ^ "\r\n");
  Buffer.add_string buf "\r\n";
  let head_len = Buffer.length buf in
  assert (head_len >= 4);
  assert (Buffer.nth buf (head_len - 4) = '\r');
  assert (Buffer.nth buf (head_len - 3) = '\n');
  assert (Buffer.nth buf (head_len - 2) = '\r');
  assert (Buffer.nth buf (head_len - 1) = '\n');
  Buffer.add_string buf body;
  Ok (Buffer.to_bytes buf)

let serialize_into resp ~buf ~off ~len =
  assert (off >= 0 && len >= 0 && off + len <= Bytes.length buf);
  match serialize resp with
  | Error e -> Error e
  | Ok bytes ->
    let n = Bytes.length bytes in
    if n > len then Error (Ax_types.Error.Internal { message = "serialize_into buffer too small" })
    else begin
      Bytes.blit bytes 0 buf off n;
      Ok n
    end
