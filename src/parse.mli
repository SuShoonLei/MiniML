val program : filename:string -> string -> (Syntax.program, Error.t) result
(** Parse [source] as a MiniML program from [filename]. [Ok] is the
    declarations, in order. [Error] is a lex error, unchanged, or a syntax error
    at the unexpected token. A syntax error names that token. An empty file is
    an empty program. This function does not raise. *)

val expr : filename:string -> string -> (Syntax.expr, Error.t) result
(** Parse [source] as one expression from [filename]. [Ok] is that expression.
    [Error] is a lex error or a syntax error, as in [program]. This function
    does not raise. *)
