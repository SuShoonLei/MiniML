type failure =
  | Infinite
  | Mismatch of Types.t * Types.t
      (** Why unification failed. [Infinite] means a variable occurs inside the
          type it would be bound to. [Mismatch] holds the two representatives
          that disagreed, with [unify]'s first argument on the left. *)

val unify : Types.t -> Types.t -> (unit, failure) result
(** [unify a b] binds variables so that [a] and [b] describe the same type. The
    binding is destructive. It fails on an occurs-check cycle or on two concrete
    types that disagree. It does not raise. *)

val lower : int -> Types.t -> unit
(** Drop every unbound variable inside the type down to [level]. Used by the
    value restriction so a non-value [let] stays monomorphic. *)
