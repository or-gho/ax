type t =
  { data : bytes
  ; mutable rpos : int
  ; mutable wpos : int
  }

let capacity b = Bytes.length b.data

let create cap =
  assert (cap > 0);
  { data = Bytes.make cap '\000'; rpos = 0; wpos = 0 }
;;

let length b = b.wpos - b.rpos

let get b i =
  if i < 0 || i >= length b then invalid_arg "Buffers.get: offset outside readable region";
  Bytes.unsafe_get b.data (b.rpos + i)
;;

let writable b = capacity b - length b

let check_slice buf off len =
  assert (off >= 0);
  assert (len >= 0);
  assert (off + len <= Bytes.length buf)
;;

let compact b =
  if b.rpos > 0
  then (
    let n = length b in
    Bytes.blit b.data b.rpos b.data 0 n;
    b.rpos <- 0;
    b.wpos <- n)
;;

let write b buf ~off ~len =
  check_slice buf off len;
  compact b;
  let n = min len (writable b) in
  if n > 0 then Bytes.blit buf off b.data b.wpos n;
  b.wpos <- b.wpos + n;
  n
;;

let read b buf ~off ~len =
  check_slice buf off len;
  let n = min len (length b) in
  if n > 0 then Bytes.blit b.data b.rpos buf off n;
  n
;;

let consume b n =
  assert (n >= 0);
  assert (n <= length b);
  b.rpos <- b.rpos + n;
  if b.rpos = b.wpos
  then (
    b.rpos <- 0;
    b.wpos <- 0)
;;

let to_bytes b =
  let n = length b in
  let out = Bytes.make n '\000' in
  if n > 0 then Bytes.blit b.data b.rpos out 0 n;
  out
;;

let clear b =
  b.rpos <- 0;
  b.wpos <- 0
;;
