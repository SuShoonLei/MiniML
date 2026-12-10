(** One token of MiniML source. [Int] is an OCaml integer (63-bit on 64-bit
    platforms). [Tyvar] keeps the leading quote. [Ident] is a lowercase name,
    including [not], [int], [bool], and [unit]. [Constr] starts with an
    uppercase letter. [Mod] is the [mod] operator. [And] is the keyword [and];
    [And_op] is [&&]. [Eof] ends the input and has length 0. *)
type token_desc =
  | Int of int
  | Bool of bool
  | Ident of string
  | Constr of string
  | Tyvar of string
  | Let
  | Rec
  | In
  | Fun
  | If
  | Then
  | Else
  | Match
  | With
  | Type
  | Of
  | And
  | Mod
  | Plus
  | Minus
  | Star
  | Slash
  | Eq
  | Ne
  | Lt
  | Le
  | Gt
  | Ge
  | And_op
  | Or_op
  | Arrow
  | Comma
  | Semi
  | Semi_semi
  | Dot
  | Colon
  | Colon_eq
  | Bang
  | Lbrace
  | Rbrace
  | Lparen
  | Rparen
  | Bar
  | Underscore
  | Eof

type token = { desc : token_desc; loc : Syntax.location }
(** A token and the span of its text. Columns follow [Syntax.location]: they
    count 1-based code points, and [end_col] is exclusive, so the length on one
    line is [end_col - start_col]. *)

val lex : filename:string -> string -> (token list, Error.t) result
(** Lex [source] as coming from [filename]. [Ok] is every token, including a
    final [Eof]. [Error] is the first problem: an illegal character, an
    unterminated comment, or an integer that does not fit in a 63-bit int. This
    function does not raise. *)

val lex_recovering : filename:string -> string -> token list * Error.t list
(** Lex [source] while recovering from illegal characters: each one is reported
    and skipped, and scanning continues. An unterminated comment or an invalid
    integer still ends the scan; that error is included in the list and the
    token list ends with [Eof]. This function does not raise. *)
