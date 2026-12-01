let deflate s =
  let n = String.length s in
  let pos = ref 0 in
  let out = Buffer.create ((n / 2) + 64) in
  Zlib.compress
    ~header:true
    (fun buf ->
       let k = min (Bytes.length buf) (n - !pos) in
       if k > 0 then Bytes.blit_string s !pos buf 0 k;
       pos := !pos + k;
       k)
    (fun buf len -> Buffer.add_subbytes out buf 0 len);
  Buffer.contents out
;;

let accepts_encoding headers name =
  match Ax.Types.Headers.get headers "accept-encoding" with
  | None -> false
  | Some v ->
    let accepts_token tok =
      let parts = String.split_on_char ';' tok in
      let head = String.trim (String.lowercase_ascii (List.hd parts)) in
      let q_zero p =
        let p = String.trim (String.lowercase_ascii p) in
        match String.index_opt p '=' with
        | Some i when String.sub p 0 i = "q" ->
          (try float_of_string (String.sub p (i + 1) (String.length p - i - 1)) = 0.0 with
           | _ -> false)
        | _ -> false
      in
      let q_zero = List.exists q_zero (List.tl parts) in
      (head = name || head = "*") && not q_zero
    in
    List.exists accepts_token (String.split_on_char ',' v)
;;

let is_excluded name =
  String.equal (String.lowercase_ascii name) "content-length"
  || String.equal (String.lowercase_ascii name) "content-encoding"
;;

let make ?min_bytes () =
  let minb = Option.value ~default:1024 min_bytes in
  fun inner ctx ->
    let resp = inner ctx in
    let body = Ax.Types.Response.body resp in
    let len = Ax.Types.Body.length body in
    let headers = Ax.Types.Response.headers resp in
    let req_headers = Ax.Types.Request.headers (Ax.Context.request ctx) in
    if
      len >= minb
      && accepts_encoding req_headers "deflate"
      && not (Ax.Types.Headers.mem headers "content-encoding")
    then (
      match Ax.Types.Body.take body with
      | None -> resp
      | Some s ->
        let compressed = deflate s in
        let base =
          Ax.Types.Headers.fold
            (fun acc name value ->
               if is_excluded name
               then acc
               else (
                 match Ax.Types.Headers.add name value acc with
                 | Ok h -> h
                 | Error _ -> acc))
            Ax.Types.Headers.empty
            headers
        in
        let h =
          match Ax.Types.Headers.add "content-encoding" "deflate" base with
          | Ok h -> h
          | Error _ -> base
        in
        Ax.Types.Response.make
          ~version:(Ax.Types.Response.version resp)
          (Ax.Types.Response.status resp)
          h
          (Ax.Types.Body.of_string compressed))
    else resp
;;
