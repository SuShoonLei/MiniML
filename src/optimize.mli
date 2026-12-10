(** Semantics-preserving Core optimizations. *)

val constant_fold : Core.expr -> Core.expr
(** Fold arithmetic, comparison, boolean-shaped [if], on literal operands. Never
    folds division or mod when the divisor is [0]. *)

val eliminate_dead : Core.expr -> Core.expr
(** Drop [let x = e in body] when [x] is unused and [e] is pure. *)

val inline_small : Core.expr -> Core.expr
(** Inline small non-recursive let-bound lambdas at full applications. *)

val expr : Core.expr -> Core.expr
(** Run fold, DCE, and inline in a loop until a fixpoint or five rounds. *)

val program : Core.program -> Core.program
(** Optimize every expression in [program]. *)

val inline_threshold : int
(** Maximum body node count for inlining. *)
