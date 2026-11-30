module type S = sig
  type 'h t

  type 'h outcome =
    | Match of 'h * Params.t
    | No_match
    | Method_not_allowed of Ax_types.Method.t list

  val create : unit -> 'h t

  val add : 'h t -> Ax_types.Method.t -> string -> 'h -> ('h t, string) result
  (** Registers [value] for [method pattern]. Duplicate (method, pattern)
      registrations are rejected. Both shipped implementations mutate in
      place and return the same ['h t]; callers MUST still use the returned
      value so the contract stays valid for persistent implementations. *)

  val lookup : 'h t -> Ax_types.Method.t -> string -> 'h outcome
  (** Postcondition: [Match] carries params produced by the matched pattern;
      [Method_not_allowed] lists methods registered for the same path in
      canonical order. Paired airlock: callee asserts params match the
      pattern's declared parameter count; caller asserts non-empty params
      whenever the route declares parameters. *)
end
