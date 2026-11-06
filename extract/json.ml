let truncate s =
  let n = String.length s in
  if n <= 120 then s else String.sub s 0 117 ^ "..."

let json_starts s =
  match String.trim s with
  | "" -> false
  | t ->
    let c = t.[0] in
    (c >= '0' && c <= '9')
    || (c >= 'a' && c <= 'z')
    || c = '{'
    || c = '['
    || c = '"'
    || c = '-'

let json ?max_bytes decode ctx =
  match Body.raw ?max_bytes ctx with
  | Error e -> Error e
  | Ok s ->
    if not (json_starts s) then
      Error (Extractor.Malformed_json (truncate s))
    else
      match decode s with
      | Ok v -> Ok v
      | Error msg ->
        Error
          (Extractor.Invalid_format
             {
               source = "json";
               name = "body";
               expected = "valid JSON value (" ^ msg ^ ")";
               raw = truncate s;
             })
