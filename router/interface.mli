module type S = sig
  type 'h t

  type 'h outcome =
    | Match of 'h * Params.t
    | No_match
    | Method_not_allowed of Ax_types.Method.t list

  val create : unit -> 'h t

  (** Registers [value] for [method pattern]. Duplicate (method, pattern)
      registrations are rejected. Implementations may be mutable or
      persistent: callers MUST use the returned ['h t] — for persistent
      implementations (e.g. [Ax_router.Radix]) the input router is unchanged. *)
  val add : 'h t -> Ax_types.Method.t -> string -> 'h -> ('h t, string) result

  (** Postcondition: [Match] carries params produced by the matched pattern;
      [Method_not_allowed] lists methods registered for the same path in
      canonical order. Paired airlock: callee asserts params match the
      pattern's declared parameter count; caller asserts non-empty params
      whenever the route declares parameters. *)
  val lookup : 'h t -> Ax_types.Method.t -> string -> 'h outcome
end
