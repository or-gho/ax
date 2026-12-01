type config =
  { cert_file : string
  ; key_file : string
  }

let validate config =
  if config.cert_file = ""
  then Error "cert_file must not be empty"
  else if config.key_file = ""
  then Error "key_file must not be empty"
  else if not (Sys.file_exists config.cert_file)
  then Error ("cert_file not found: " ^ config.cert_file)
  else if not (Sys.file_exists config.key_file)
  then Error ("key_file not found: " ^ config.key_file)
  else Ok config
;;
