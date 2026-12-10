(** Lower surface [Syntax] to [Core], and lift Core back for Eval/Compile. *)

val program : Syntax.program -> Core.program
(** Desugar [program]: unique binders, nested lambdas, [&&]/[||] as [if],
    records as named tuples, binops as [Prim]. *)

val to_syntax : Core.program -> Syntax.program
(** Invert lowering enough for the interpreter and VM backends. *)
