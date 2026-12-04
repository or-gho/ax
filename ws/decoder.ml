type frag =
  { kind : int
  ; buf : Buffer.t
  ; mutable size : int
  }

type t =
  { limits : Types.limits
  ; require_mask : bool
  ; mutable pending : bytes
  ; mutable plen : int
  ; mutable pcap : int
  ; mutable frag : frag option
  ; mutable failed : (Types.close_code * string) option
  (* Parsed header fields of the frame at the head of [pending]; written
     by [parse_header] so a successful parse allocates nothing. *)
  ; mutable h_fin : bool
  ; mutable h_opcode : int
  ; mutable h_plen : int
  ; mutable h_poff : int
  ; mutable h_total : int
  }

(* [HOkt] is a constant constructor: header fields live in [t.h_*] so a
   successfully parsed frame header costs zero heap words. *)
type hres =
  | HNeed
  | HBad of Types.close_code * string
  | HOk

let fin_mask = 0x80
let rsv_mask = 0x70
let opcode_mask = 0x0F
let mask_bit = 0x80
let len7_mask = 0x7F
let byte t i = Char.code (Bytes.unsafe_get t.pending i)
let proto reason = HBad (Types.Protocol_error, reason)
let too_big reason = HBad (Types.Message_too_big, reason)

let valid_opcode = function
  | 0 | 1 | 2 | 8 | 9 | 10 -> true
  | _ -> false
;;

(* Parses the frame header and validates every cheap invariant without
   touching payload bytes. [HNeed] means the pending buffer does not yet
   hold the full header; limit checks fire as soon as the header is
   complete, BEFORE any payload allocation. *)
let parse_header t =
  if t.plen < 2
  then HNeed
  else (
    let b0 = byte t 0 in
    let b1 = byte t 1 in
    let fin = b0 land fin_mask <> 0 in
    let opcode = b0 land opcode_mask in
    if b0 land rsv_mask <> 0
    then proto "non-zero RSV bits"
    else if not (valid_opcode opcode)
    then proto "reserved opcode"
    else (
      let masked = b1 land mask_bit <> 0 in
      if masked <> t.require_mask
      then proto "mask bit mismatch"
      else (
        let len7 = b1 land len7_mask in
        let hlen = if len7 = 126 then 4 else if len7 = 127 then 10 else 2 in
        let mlen = if masked then 4 else 0 in
        if t.plen < hlen + mlen
        then HNeed
        else (
          let payload_len =
            if len7 < 126
            then len7
            else if len7 = 126
            then (
              let v = (byte t 2 lsl 8) lor byte t 3 in
              if v < 126 then -1 else v)
            else if byte t 2 land 0x80 <> 0
            then -2
            else (
              let v = ref 0L in
              for i = 0 to 7 do
                v
                := Int64.logor
                     !v
                     (Int64.shift_left (Int64.of_int (byte t (2 + i))) (8 * (7 - i)))
              done;
              if Int64.compare !v 65536L < 0
              then -1
              else if Int64.compare !v (Int64.of_int max_int) > 0
              then -2
              else Int64.to_int !v)
          in
          if payload_len = -1
          then proto "non-minimal payload length"
          else if payload_len = -2
          then proto "payload length overflow"
          else if opcode >= 8 && ((not fin) || payload_len > 125)
          then proto "invalid control frame"
          else if payload_len > t.limits.max_frame_bytes
          then too_big "frame exceeds max_frame_bytes"
          else (
            let frag_bad =
              (opcode = 0 && t.frag = None)
              || ((opcode = 1 || opcode = 2) && t.frag <> None)
            in
            let acc =
              match t.frag with
              | Some f -> f.size
              | None -> 0
            in
            if frag_bad
            then proto "fragmentation order violation"
            else if opcode <= 2 && acc + payload_len > t.limits.max_message_bytes
            then too_big "message exceeds max_message_bytes"
            else (
              let payload_off = hlen + mlen in
              let total = payload_off + payload_len in
              if t.plen < total
              then HNeed
              else (
                t.h_fin <- fin;
                t.h_opcode <- opcode;
                t.h_plen <- payload_len;
                t.h_poff <- payload_off;
                t.h_total <- total;
                HOk)))))))
;;

(* Copies the payload out of [t.pending], unmasking when required. The
   masked path XORs four payload bytes per step against the 32-bit mask
   key (mask index [j land 3] repeats every group of four). *)
let take_payload t =
  let off = t.h_poff in
  let len = t.h_plen in
  if not t.require_mask
  then Bytes.sub_string t.pending off len
  else (
    let out = Bytes.create len in
    (* The 4-byte mask key always sits at [off-4..off-1] (mlen = 4 was
       required to reach this point). *)
    let mask = Bytes.get_int32_ne t.pending (off - 4) in
    let n4 = len land lnot 3 in
    let i = ref 0 in
    while !i < n4 do
      Bytes.set_int32_ne out !i (Int32.logxor (Bytes.get_int32_ne t.pending (off + !i)) mask);
      i := !i + 4
    done;
    while !i < len do
      let m = byte t (off - 4 + (!i land 3)) in
      Bytes.unsafe_set out !i (Char.chr (byte t (off + !i) lxor m));
      incr i
    done;
    Bytes.unsafe_to_string out)
;;

let consume t =
  let rest = t.plen - t.h_total in
  if rest > 0 then Bytes.blit t.pending t.h_total t.pending 0 rest;
  t.plen <- rest
;;

let utf8_ok = String.is_valid_utf_8

type step =
  | Step of Types.event option
  | Bad of Types.close_code * string

let finish_message t f =
  let s = Buffer.contents f.buf in
  if f.kind = 1 && not (utf8_ok s)
  then Bad (Types.Invalid_payload, "invalid UTF-8 in text message")
  else (
    t.frag <- None;
    Step (Some (Types.Message (if f.kind = 1 then Types.Text s else Types.Binary s))))
;;

let data_frame t opcode fin payload =
  if fin
  then
    if opcode = 1 && not (utf8_ok payload)
    then Bad (Types.Invalid_payload, "invalid UTF-8 in text message")
    else
      Step
        (Some
           (Types.Message
              (if opcode = 1 then Types.Text payload else Types.Binary payload)))
  else (
    let f =
      { kind = opcode
      ; buf = Buffer.create (min (String.length payload) t.limits.max_message_bytes)
      ; size = String.length payload
      }
    in
    Buffer.add_string f.buf payload;
    t.frag <- Some f;
    Step None)
;;

let continuation t fin payload =
  match t.frag with
  | None -> Bad (Types.Protocol_error, "orphan continuation")
  | Some f ->
    Buffer.add_string f.buf payload;
    f.size <- f.size + String.length payload;
    if fin then finish_message t f else Step None
;;

let close_frame payload =
  let n = String.length payload in
  if n = 0
  then Step (Some (Types.Close None))
  else if n = 1
  then Bad (Types.Protocol_error, "close payload too short")
  else (
    let code = (Char.code payload.[0] lsl 8) lor Char.code payload.[1] in
    match Types.code_of_int code with
    | None -> Bad (Types.Protocol_error, "invalid close status code")
    | Some c ->
      let reason = String.sub payload 2 (n - 2) in
      if not (utf8_ok reason)
      then Bad (Types.Invalid_payload, "invalid UTF-8 in close reason")
      else Step (Some (Types.Close (Some (c, reason)))))
;;

let dispatch t opcode fin payload =
  match opcode with
  | 1 | 2 -> data_frame t opcode fin payload
  | 0 -> continuation t fin payload
  | 8 -> close_frame payload
  | 9 -> Step (Some (Types.Ping payload))
  | 10 -> Step (Some (Types.Pong payload))
  | _ -> Bad (Types.Protocol_error, "reserved opcode")
;;

let rec feed_loop t acc =
  match parse_header t with
  | HNeed -> Ok (List.rev acc)
  | HBad (code, reason) ->
    t.failed <- Some (code, reason);
    Error (code, reason)
  | HOk ->
    let payload = take_payload t in
    consume t;
    (match dispatch t t.h_opcode t.h_fin payload with
     | Step (Some ev) -> feed_loop t (ev :: acc)
     | Step None -> feed_loop t acc
     | Bad (code, reason) ->
       t.failed <- Some (code, reason);
       Error (code, reason))
;;

let ensure_capacity t need =
  if need > t.pcap
  then (
    let ncap = max need (t.pcap * 2) in
    let nb = Bytes.create ncap in
    if t.plen > 0 then Bytes.blit t.pending 0 nb 0 t.plen;
    t.pending <- nb;
    t.pcap <- ncap)
;;

let create ?limits ?require_mask () =
  { limits =
      (match limits with
       | Some l -> l
       | None -> Types.default_limits)
  ; require_mask =
      (match require_mask with
       | Some r -> r
       | None -> true)
  ; pending = Bytes.create 16384
  ; plen = 0
  ; pcap = 16384
  ; frag = None
  ; failed = None
  ; h_fin = false
  ; h_opcode = 0
  ; h_plen = 0
  ; h_poff = 0
  ; h_total = 0
  }
;;

let feed t buf ~off ~len =
  assert (off >= 0);
  assert (len >= 0);
  assert (off + len <= Bytes.length buf);
  match t.failed with
  | Some (code, reason) -> Error (code, reason)
  | None ->
    ensure_capacity t (t.plen + len);
    if len > 0 then Bytes.blit buf off t.pending t.plen len;
    t.plen <- t.plen + len;
    feed_loop t []
;;
