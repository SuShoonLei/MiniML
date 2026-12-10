val program : filename:string -> string -> (Syntax.program, Error.t) result
(** Parse [source] as a MiniML program from [filename]. [Ok] is the
    declarations, in order. [Error] is a lex error, unchanged, or a syntax error
    at the unexpected token. A syntax error is a [Syntax_message] from the
    Menhir state in [Parser_messages]. An empty file is an empty program. This
    function does not raise. *)

val program_recovering :
  filename:string -> string -> Syntax.program * Error.t list
(** Parse [source], recovering after syntax errors. A source that parses as a
    whole is returned as is (plus any skipped illegal characters). Otherwise,
    tokens are skipped until the next top-level boundary: a [let] or [type] at
    column 1, or [;;]. Parsing then continues, so several errors can be reported
    in one run (at most 20). Illegal characters are reported and skipped by the
    lexer. Successful declarations before and after a failed chunk are kept in
    the partial AST. If any error is present, callers should not run the type
    checker.

    Limitation: in a source that has a syntax error, a nested [let] or [type]
    that begins at column 1 is treated as a boundary, so recovery may restart
    there even though it is not top-level. This function does not raise. *)

val expr : filename:string -> string -> (Syntax.expr, Error.t) result
(** Parse [source] as one expression from [filename]. [Ok] is that expression.
    [Error] is a lex error or a syntax error, as in [program]. This function
    does not raise. *)
