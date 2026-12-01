external epoch_seconds : unit -> int = "ax_epoch_seconds" [@@noalloc]

external writev_arrays
  :  Unix.file_descr
  -> bytes array
  -> int array
  -> int array
  -> int
  -> int
  = "ax_writev_arrays"
