module Sha1 = struct
  let rotate_left x n = (x lsl n) lor (x lsr (32 - n)) land 0xFFFFFFFF

  let digest input =
    let ml = String.length input in
    let bitlen = Int64.mul (Int64.of_int ml) 8L in
    let total = (ml + 9 + 63) / 64 * 64 in
    let msg = Bytes.make total '\x00' in
    Bytes.blit_string input 0 msg 0 ml;
    Bytes.unsafe_set msg ml '\x80';
    for i = 0 to 7 do
      Bytes.unsafe_set
        msg
        (total - 1 - i)
        (Char.chr
           (Int64.to_int (Int64.logand (Int64.shift_right_logical bitlen (8 * i)) 0xFFL)))
    done;
    let h0 = ref 0x67452301 in
    let h1 = ref 0xEFCDAB89 in
    let h2 = ref 0x98BADCFE in
    let h3 = ref 0x10325476 in
    let h4 = ref 0xC3D2E1F0 in
    let w = Array.make 80 0 in
    for blk = 0 to (total / 64) - 1 do
      let off = blk * 64 in
      for i = 0 to 15 do
        let p = off + (i * 4) in
        w.(i)
        <- (Char.code (Bytes.unsafe_get msg p) lsl 24)
           lor (Char.code (Bytes.unsafe_get msg (p + 1)) lsl 16)
           lor (Char.code (Bytes.unsafe_get msg (p + 2)) lsl 8)
           lor Char.code (Bytes.unsafe_get msg (p + 3))
      done;
      for i = 16 to 79 do
        w.(i) <- rotate_left (w.(i - 3) lxor w.(i - 8) lxor w.(i - 14) lxor w.(i - 16)) 1
      done;
      let a = ref !h0
      and b = ref !h1
      and c = ref !h2 in
      let d = ref !h3
      and e = ref !h4 in
      for i = 0 to 79 do
        let f, k =
          if i < 20
          then !b land !c lor (lnot !b land !d), 0x5A827999
          else if i < 40
          then !b lxor !c lxor !d, 0x6ED9EBA1
          else if i < 60
          then !b land !c lor (!b land !d) lor (!c land !d), 0x8F1BBCDC
          else !b lxor !c lxor !d, 0xCA62C1D6
        in
        let tmp = (rotate_left !a 5 + f + !e + k + w.(i)) land 0xFFFFFFFF in
        e := !d;
        d := !c;
        c := rotate_left !b 30;
        b := !a;
        a := tmp
      done;
      h0 := (!h0 + !a) land 0xFFFFFFFF;
      h1 := (!h1 + !b) land 0xFFFFFFFF;
      h2 := (!h2 + !c) land 0xFFFFFFFF;
      h3 := (!h3 + !d) land 0xFFFFFFFF;
      h4 := (!h4 + !e) land 0xFFFFFFFF
    done;
    let hs = [ !h0; !h1; !h2; !h3; !h4 ] in
    let out = Bytes.create 20 in
    List.iteri
      (fun i h ->
         for j = 0 to 3 do
           Bytes.unsafe_set
             out
             ((i * 4) + j)
             (Char.chr ((h lsr (24 - (8 * j))) land 0xFF))
         done)
      hs;
    Bytes.unsafe_to_string out
  ;;
end

module Base64 = struct
  let alphabet = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"

  let encode src =
    let n = String.length src in
    let out = Buffer.create ((n + 2) / 3 * 4) in
    let i = ref 0 in
    while !i + 3 <= n do
      let v =
        (Char.code src.[!i] lsl 16)
        lor (Char.code src.[!i + 1] lsl 8)
        lor Char.code src.[!i + 2]
      in
      Buffer.add_char out alphabet.[(v lsr 18) land 0x3F];
      Buffer.add_char out alphabet.[(v lsr 12) land 0x3F];
      Buffer.add_char out alphabet.[(v lsr 6) land 0x3F];
      Buffer.add_char out alphabet.[v land 0x3F];
      i := !i + 3
    done;
    let rem = n - !i in
    if rem = 1
    then (
      let v = Char.code src.[!i] lsl 16 in
      Buffer.add_char out alphabet.[(v lsr 18) land 0x3F];
      Buffer.add_char out alphabet.[(v lsr 12) land 0x3F];
      Buffer.add_string out "==")
    else if rem = 2
    then (
      let v = (Char.code src.[!i] lsl 16) lor (Char.code src.[!i + 1] lsl 8) in
      Buffer.add_char out alphabet.[(v lsr 18) land 0x3F];
      Buffer.add_char out alphabet.[(v lsr 12) land 0x3F];
      Buffer.add_char out alphabet.[(v lsr 6) land 0x3F];
      Buffer.add_string out "=");
    Buffer.contents out
  ;;

  let value c =
    let v = Char.code c in
    if v >= Char.code 'A' && v <= Char.code 'Z'
    then v - Char.code 'A'
    else if v >= Char.code 'a' && v <= Char.code 'z'
    then v - Char.code 'a' + 26
    else if v >= Char.code '0' && v <= Char.code '9'
    then v - Char.code '0' + 52
    else if c = '+'
    then 62
    else if c = '/'
    then 63
    else -1
  ;;

  (* Strict RFC 4648 decode: length must be a multiple of 4, '=' padding
     only in the final group. Returns [None] on any violation. *)
  let decode s =
    let n = String.length s in
    if n mod 4 <> 0
    then None
    else (
      let out = Buffer.create (n / 4 * 3) in
      let rec group i =
        if i >= n
        then Some (Buffer.contents out)
        else (
          let c0 = s.[i]
          and c1 = s.[i + 1]
          and c2 = s.[i + 2]
          and c3 = s.[i + 3] in
          let v0 = value c0
          and v1 = value c1 in
          let v2 = if c2 = '=' then -2 else value c2 in
          let v3 = if c3 = '=' then -2 else value c3 in
          if v0 < 0 || v1 < 0 || v2 = -1 || v3 = -1
          then None
          else if i + 4 < n && (v2 = -2 || v3 = -2)
          then None
          else if v2 = -2 && v3 <> -2
          then None
          else (
            Buffer.add_char out (Char.chr ((v0 lsl 2) lor (v1 lsr 4)));
            if v2 <> -2
            then Buffer.add_char out (Char.chr (((v1 land 0xF) lsl 4) lor (v2 lsr 2)))
            else ();
            if v3 <> -2
            then Buffer.add_char out (Char.chr (((v2 land 3) lsl 6) lor v3))
            else ();
            group (i + 4)))
      in
      group 0)
  ;;
end

let guid = "258EAFA5-E914-47DA-95CA-C5AB0DC85B11"
let accept_key key = Base64.encode (Sha1.digest (key ^ guid))

type validation =
  | Accept of string
  | Bad_request of string
  | Upgrade_required

let header_get req name = Ax_types.Headers.get (Ax_types.Request.headers req) name

let trim s =
  let b = ref 0
  and e = ref (String.length s) in
  while !b < !e && (s.[!b] = ' ' || s.[!b] = '\t') do
    incr b
  done;
  while !e > !b && (s.[!e - 1] = ' ' || s.[!e - 1] = '\t') do
    decr e
  done;
  String.sub s !b (!e - !b)
;;

let lower_eq v want = String.lowercase_ascii (trim v) = want
let ascii_lower c = if c >= 'A' && c <= 'Z' then Char.chr (Char.code c + 32) else c

(* Zero-alloc token scan over a comma-separated header value; [want] must
   already be lowercase. *)
let ci_token_mem v want =
  let n = String.length v in
  let w = String.length want in
  let rec skip i =
    if i < n && (v.[i] = ' ' || v.[i] = '\t' || v.[i] = ',') then skip (i + 1) else i
  in
  let rec scan i =
    if i >= n
    then false
    else (
      let s = ref i in
      while !s < n && v.[!s] <> ',' && v.[!s] <> ' ' && v.[!s] <> '\t' do
        incr s
      done;
      let e = ref !s in
      while !e > i && (v.[!e - 1] = ' ' || v.[!e - 1] = '\t') do
        decr e
      done;
      let tok_len = !e - i in
      let eq =
        tok_len = w
        &&
        let rec go k = k >= w || (ascii_lower v.[i + k] = want.[k] && go (k + 1)) in
        go 0
      in
      eq
      ||
      let n_i = skip (!s + 1) in
      n_i < n && scan n_i)
  in
  scan (skip 0)
;;

let valid_key key =
  String.length key = 24
  &&
  match Base64.decode key with
  | Some b -> String.length b = 16
  | None -> false
;;

let header_get req name = Ax_types.Headers.get (Ax_types.Request.headers req) name

let non_empty_header req name =
  match header_get req name with
  | Some v -> trim v <> ""
  | None -> false
;;

let check_upgrade_header req =
  match header_get req "upgrade" with
  | Some v when lower_eq v "websocket" -> true
  | _ -> false
;;

let check_connection_upgrade req =
  match header_get req "connection" with
  | Some v -> ci_token_mem v "upgrade"
  | None -> false
;;

let check_version_13 req =
  match header_get req "sec-websocket-version" with
  | Some v -> trim v = "13"
  | None -> false
;;

let validate req =
  if Ax_types.Request.version req <> Ax_types.Version.Http11
  then Bad_request "handshake requires HTTP/1.1"
  else if Ax_types.Request.method_ req <> Ax_types.Method.Get
  then Bad_request "handshake requires GET"
  else if not (non_empty_header req "host")
  then Bad_request "missing Host header"
  else if not (check_upgrade_header req)
  then Bad_request "missing or invalid Upgrade header"
  else if not (check_connection_upgrade req)
  then Bad_request "missing Connection: upgrade token"
  else if not (check_version_13 req)
  then Upgrade_required
  else (
    match header_get req "sec-websocket-key" with
    | Some key when valid_key key -> Accept (accept_key key)
    | _ -> Bad_request "missing or invalid Sec-WebSocket-Key")
;;

let must_status code reason =
  match Ax_types.Status.make code reason with
  | Some s -> s
  | None -> assert false
;;

let response ?subprotocol accept =
  let fields =
    match subprotocol with
    | Some sp ->
      [ "upgrade", "websocket"
      ; "connection", "Upgrade"
      ; "sec-websocket-accept", accept
      ; "sec-websocket-protocol", sp
      ]
    | None ->
      [ "upgrade", "websocket"; "connection", "Upgrade"; "sec-websocket-accept", accept ]
  in
  let resp =
    Ax_types.Response.make
      (must_status 101 "Switching Protocols")
      (Ax_types.Headers.of_list_exn fields)
      (Ax_types.Body.of_string "")
  in
  assert (Ax_types.Status.code (Ax_types.Response.status resp) = 101);
  assert (Ax_types.Headers.mem (Ax_types.Response.headers resp) "sec-websocket-accept");
  resp
;;

let split_tokens v =
  let rec go i acc =
    if i >= String.length v
    then List.rev acc
    else (
      let j = ref i in
      while !j < String.length v && v.[!j] <> ',' do
        incr j
      done;
      let tok = trim (String.sub v i (!j - i)) in
      go (!j + 1) (if tok = "" then acc else tok :: acc))
  in
  go 0 []
;;

(* Server-side subprotocol negotiation: [supported] is the server's
   [~subprotocols] list (already filtered non-empty by the caller).
   Picks the first client-offered token that the server supports;
   [Error] when the client offered protocols but none intersect. *)
let select_subprotocol supported req =
  match header_get req "sec-websocket-protocol" with
  | None -> Ok None
  | Some v ->
    let offered = split_tokens v in
    if offered = []
    then Ok None
    else (
      match List.find_opt (fun t -> List.mem t supported) offered with
      | Some t -> Ok (Some t)
      | None -> Error "no common Sec-WebSocket-Protocol")
;;
