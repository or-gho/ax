type t

type backend =
  | Epoll
  | Kqueue
  | Poll
  | Auto

let flag_read = 1
let flag_write = 2
let flag_error = 4
let flag_hup = 8

external c_create : int -> int -> t = "ax_poller_create"
external c_add : t -> Unix.file_descr -> int -> bool -> bool -> unit = "ax_poller_add"

external c_modify
  :  t
  -> Unix.file_descr
  -> int
  -> bool
  -> bool
  -> unit
  = "ax_poller_modify"

external c_remove : t -> Unix.file_descr -> unit = "ax_poller_remove"
external c_wait : t -> int -> int = "ax_poller_wait"
external c_event_id : t -> int -> int = "ax_poller_event_id" [@@noalloc]
external c_event_flags : t -> int -> int = "ax_poller_event_flags" [@@noalloc]
external c_wakeup : t -> unit = "ax_poller_wakeup"
external c_close : t -> unit = "ax_poller_close"
external c_backend_name : t -> string = "ax_poller_backend_name"
external descr_of_fd : Unix.file_descr -> int = "ax_descr_of_fd"

let backend_code = function
  | Epoll -> 1
  | Kqueue -> 2
  | Poll -> 3
  | Auto -> 0
;;

let env_backend () =
  match Sys.getenv_opt "AX_POLLER" with
  | None -> Auto
  | Some "epoll" -> Epoll
  | Some "kqueue" -> Kqueue
  | Some "poll" -> Poll
  | Some s -> invalid_arg ("AX_POLLER: unknown backend " ^ s)
;;

let create ?backend () ~max_events =
  let b = Option.value ~default:(env_backend ()) backend in
  c_create (backend_code b) max_events
;;

let add t fd ~id ~read ~write = c_add t fd id read write
let modify t fd ~id ~read ~write = c_modify t fd id read write
let remove t fd = c_remove t fd
let wait t ~timeout_ms = c_wait t timeout_ms
let[@inline] [@zero_alloc] event_id t i = c_event_id t i
let[@inline] [@zero_alloc] event_flags t i = c_event_flags t i
let wakeup t = c_wakeup t
let close t = c_close t
let backend_name t = c_backend_name t
