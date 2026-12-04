let opcode_continuation = 0
let opcode_text = 1
let opcode_binary = 2
let opcode_close = 8
let opcode_ping = 9
let opcode_pong = 10
let fin_mask = 0x80
let rsv_mask = 0x70
let opcode_mask = 0x0F
let mask_bit = 0x80
let[@inline] [@zero_alloc] payload_len_len len =
  if len <= 125 then 0 else if len <= 0xFFFF then 2 else 8
let[@inline] [@zero_alloc] header_len len = 2 + payload_len_len len

(* Writes the extended payload-length field at [pos] (already past the two
   base header bytes); returns the offset just past it. *)
let write_ext_len buf pos payload_len =
  if payload_len <= 125
  then pos
  else if payload_len <= 0xFFFF
  then (
    Bytes.unsafe_set buf pos (Char.chr 126);
    Bytes.unsafe_set buf (pos + 1) (Char.chr ((payload_len lsr 8) land 0xFF));
    Bytes.unsafe_set buf (pos + 2) (Char.chr (payload_len land 0xFF));
    pos + 3)
  else (
    Bytes.unsafe_set buf pos (Char.chr 127);
    for i = 0 to 7 do
      Bytes.unsafe_set
        buf
        (pos + 1 + i)
        (Char.chr ((payload_len lsr (56 - (8 * i))) land 0xFF))
    done;
    pos + 9)
;;

let encode_into ~opcode ~fin ~payload buf ~off =
  assert (opcode >= 0 && opcode <= 15);
  let len = String.length payload in
  assert (off + header_len len + len <= Bytes.length buf);
  Bytes.unsafe_set buf off (Char.chr ((if fin then fin_mask else 0) lor opcode));
  let pos =
    if len <= 125
    then (
      Bytes.unsafe_set buf (off + 1) (Char.chr len);
      off + 2)
    else write_ext_len buf (off + 1) len
  in
  Bytes.blit_string payload 0 buf pos len;
  pos + len - off
;;

let encode ~opcode ~fin ~payload =
  let len = String.length payload in
  let buf = Bytes.create (header_len len + len) in
  ignore (encode_into ~opcode ~fin ~payload buf ~off:0);
  Bytes.unsafe_to_string buf
;;

let encode_text payload = encode ~opcode:opcode_text ~fin:true ~payload
let encode_binary payload = encode ~opcode:opcode_binary ~fin:true ~payload
let encode_ping ?(payload = "") () = encode ~opcode:opcode_ping ~fin:true ~payload
let encode_pong ?(payload = "") () = encode ~opcode:opcode_pong ~fin:true ~payload

(* [close_wire_len]: total payload bytes of a Close frame — 0/2-byte
   status prefix plus the UTF-8 reason. *)
let[@inline] [@zero_alloc] close_wire_len ?code reason =
  (match code with
   | None -> 0
   | Some _ -> 2)
  + String.length (Option.value reason ~default:"")
;;

(* Writes the Close payload (status code then reason) at [pos]; returns
   the offset just past it. *)
let write_close_payload buf pos ?code reason =
  let pos =
    match code with
    | None -> pos
    | Some c ->
      let n = Types.code_to_int c in
      Bytes.unsafe_set buf pos (Char.chr ((n lsr 8) land 0xFF));
      Bytes.unsafe_set buf (pos + 1) (Char.chr (n land 0xFF));
      pos + 2
  in
  match reason with
  | None -> pos
  | Some r ->
    Bytes.blit_string r 0 buf pos (String.length r);
    pos + String.length r
;;

(* Single-allocation Close frame: header and payload land in one buffer,
   avoiding the intermediate payload string [close_payload] used to build. *)
let encode_close ?code ?reason () =
  let plen = close_wire_len ?code reason in
  let buf = Bytes.create (header_len plen + plen) in
  Bytes.unsafe_set buf 0 (Char.chr (fin_mask lor opcode_close));
  let pos =
    if plen <= 125
    then (
      Bytes.unsafe_set buf 1 (Char.chr plen);
      2)
    else write_ext_len buf 1 plen
  in
  let pos = write_close_payload buf pos ?code reason in
  assert (pos = Bytes.length buf);
  Bytes.unsafe_to_string buf
;;

(* Client-side helper for tests: emits a MASKed frame with a deterministic
   4-byte mask ([mask] packs its bytes little-endian: byte k occupies bits
   8k..8k+7). Server frames never carry the mask bit. *)
let encode_masked_client_frame ~opcode ~fin ~payload ?(mask = 0x01020304) () =
  let len = String.length payload in
  let masked = Bytes.create len in
  for i = 0 to len - 1 do
    let k = i land 3 in
    let m = (mask lsr (8 * k)) land 0xFF in
    Bytes.unsafe_set masked i (Char.chr (Char.code payload.[i] lxor m))
  done;
  let buf = Bytes.create (header_len len + 4 + len) in
  Bytes.unsafe_set buf 0 (Char.chr ((if fin then fin_mask else 0) lor opcode));
  let pos = ref 1 in
  if len <= 125
  then (
    Bytes.unsafe_set buf !pos (Char.chr (mask_bit lor len));
    incr pos)
  else if len <= 0xFFFF
  then (
    Bytes.unsafe_set buf !pos (Char.chr (mask_bit lor 126));
    Bytes.unsafe_set buf (!pos + 1) (Char.chr ((len lsr 8) land 0xFF));
    Bytes.unsafe_set buf (!pos + 2) (Char.chr (len land 0xFF));
    pos := !pos + 3)
  else (
    Bytes.unsafe_set buf !pos (Char.chr (mask_bit lor 127));
    for i = 0 to 7 do
      Bytes.unsafe_set buf (!pos + 1 + i) (Char.chr ((len lsr (56 - (8 * i))) land 0xFF))
    done;
    pos := !pos + 9);
  for i = 0 to 3 do
    Bytes.unsafe_set buf !pos (Char.chr ((mask lsr (8 * i)) land 0xFF));
    incr pos
  done;
  Bytes.blit masked 0 buf !pos len;
  Bytes.unsafe_to_string buf
;;
