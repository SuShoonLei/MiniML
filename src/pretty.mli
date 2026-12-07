val expr : Syntax.expr -> string
(** Print [expr] with parentheses around every compound node, so the text shows
    how the expression was parsed. Atoms are printed as written. Locations are
    not printed. *)

val value : Eval.value -> string
(** Print a runtime [value]. Functions are [<fun>]. Locations are not printed.
*)

val type_decl : Syntax.type_decl -> string
(** Print a [type] declaration, with no trailing newline. *)

val program : Syntax.program -> string
(** Print [program], one declaration per line, with no trailing newline.
    Expressions inside a declaration use [expr]. *)
