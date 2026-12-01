(** Contract: never calls the inner handler when [verify] returns [Error resp];
    on [Ok principal] it stores [principal] under [key] before calling the
    inner handler. Missing/invalid bearer tokens produce 401 via [resp]. *)
val bearer
  :  key:'principal Core.Context.key
  -> verify:(string -> ('principal, Ax_types.Response.t) result)
  -> Core.Middleware.t
