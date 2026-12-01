(* RFC 7231 IMF-fixdate: "Wed, 02 Dec 2026 00:41:00 GMT".
   Civil-from-days (Howard Hinnant's algorithm); all arithmetic is on
   non-negative day counts after the epoch offset. *)

let weekday_names = [| "Sun"; "Mon"; "Tue"; "Wed"; "Thu"; "Fri"; "Sat" |]

let month_names =
  [| "Jan"; "Feb"; "Mar"; "Apr"; "May"; "Jun"; "Jul"; "Aug"; "Sep"; "Oct"; "Nov"; "Dec" |]
;;

let pad2 n = if n < 10 then "0" ^ string_of_int n else string_of_int n

let civil_from_days z0 =
  (* z = days since 1970-01-01 *)
  let z = z0 + 719468 in
  let era = z / 146097 in
  let doe = z - (era * 146097) in
  let yoe = (doe - (doe / 1460) + (doe / 36524) - (doe / 146096)) / 365 in
  let y = yoe + (era * 400) in
  let doy = doe - ((365 * yoe) + (yoe / 4) - (yoe / 100)) in
  let mp = ((5 * doy) + 2) / 153 in
  let d = doy - (((153 * mp) + 2) / 5) + 1 in
  let m = mp + if mp < 10 then 3 else -9 in
  let year = if m <= 2 then y + 1 else y in
  year, m, d
;;

let format_gmt epoch =
  let days = epoch / 86400 in
  let secs = epoch - (days * 86400) in
  let year, month, day = civil_from_days days in
  let hh = secs / 3600 in
  let mm = secs / 60 mod 60 in
  let ss = secs mod 60 in
  (* 1970-01-01 was Thursday; weekday index with Sunday = 0. *)
  let wd = (days + 4) mod 7 in
  let buf = Buffer.create 30 in
  Buffer.add_string buf weekday_names.(wd);
  Buffer.add_string buf ", ";
  Buffer.add_string buf (pad2 day);
  Buffer.add_string buf " ";
  Buffer.add_string buf month_names.(month - 1);
  Buffer.add_string buf " ";
  Buffer.add_string buf (string_of_int year);
  Buffer.add_string buf " ";
  Buffer.add_string buf (pad2 hh);
  Buffer.add_char buf ':';
  Buffer.add_string buf (pad2 mm);
  Buffer.add_char buf ':';
  Buffer.add_string buf (pad2 ss);
  Buffer.add_string buf " GMT";
  Buffer.contents buf
;;

(* Cached (epoch_second, "Date: ...\r\n\r\n") — the suffix already carries
   the header line and the blank line, so the hot path can splice it
   between the head-minus-CRLF and the body with zero concatenation. *)
let cache = Atomic.make (-1, "")

let refresh () =
  let now = Writev.epoch_seconds () in
  let s = "Date: " ^ format_gmt now ^ "\r\n\r\n" in
  Atomic.set cache (now, s);
  s
;;

let current_header_suffix () =
  let sec, s = Atomic.get cache in
  if sec = Writev.epoch_seconds () then s else refresh ()
;;
