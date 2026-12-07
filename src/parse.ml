(** Turn a token list into an AST. Locations on the AST are the token spans, and
    columns stay code points because the lexer already counted them. *)

open Syntax

let spell = function
  | Lexer.Int n -> string_of_int n
  | Lexer.Bool true -> "true"
  | Lexer.Bool false -> "false"
  | Lexer.Ident s | Lexer.Constr s | Lexer.Tyvar s -> s
  | Lexer.Let -> "let"
  | Lexer.Rec -> "rec"
  | Lexer.In -> "in"
  | Lexer.Fun -> "fun"
  | Lexer.If -> "if"
  | Lexer.Then -> "then"
  | Lexer.Else -> "else"
  | Lexer.Match -> "match"
  | Lexer.With -> "with"
  | Lexer.Type -> "type"
  | Lexer.Of -> "of"
  | Lexer.And -> "and"
  | Lexer.Mod -> "mod"
  | Lexer.Plus -> "+"
  | Lexer.Minus -> "-"
  | Lexer.Star -> "*"
  | Lexer.Slash -> "/"
  | Lexer.Eq -> "="
  | Lexer.Ne -> "<>"
  | Lexer.Lt -> "<"
  | Lexer.Le -> "<="
  | Lexer.Gt -> ">"
  | Lexer.Ge -> ">="
  | Lexer.And_op -> "&&"
  | Lexer.Or_op -> "||"
  | Lexer.Arrow -> "->"
  | Lexer.Comma -> ","
  | Lexer.Semi_semi -> ";;"
  | Lexer.Lparen -> "("
  | Lexer.Rparen -> ")"
  | Lexer.Bar -> "|"
  | Lexer.Underscore -> "_"
  | Lexer.Eof -> "eof"

let menhir_token = function
  | Lexer.Int n -> Parser.INT n
  | Lexer.Bool b -> Parser.BOOL b
  | Lexer.Ident s -> Parser.IDENT s
  | Lexer.Constr s -> Parser.CONSTR s
  | Lexer.Tyvar s -> Parser.TYVAR s
  | Lexer.Let -> Parser.LET
  | Lexer.Rec -> Parser.REC
  | Lexer.In -> Parser.IN
  | Lexer.Fun -> Parser.FUN
  | Lexer.If -> Parser.IF
  | Lexer.Then -> Parser.THEN
  | Lexer.Else -> Parser.ELSE
  | Lexer.Match -> Parser.MATCH
  | Lexer.With -> Parser.WITH
  | Lexer.Type -> Parser.TYPE
  | Lexer.Of -> Parser.OF
  | Lexer.And -> Parser.AND
  | Lexer.Mod -> Parser.MOD
  | Lexer.Plus -> Parser.PLUS
  | Lexer.Minus -> Parser.MINUS
  | Lexer.Star -> Parser.STAR
  | Lexer.Slash -> Parser.SLASH
  | Lexer.Eq -> Parser.EQ
  | Lexer.Ne -> Parser.NE
  | Lexer.Lt -> Parser.LT
  | Lexer.Le -> Parser.LE
  | Lexer.Gt -> Parser.GT
  | Lexer.Ge -> Parser.GE
  | Lexer.And_op -> Parser.AND_OP
  | Lexer.Or_op -> Parser.OR_OP
  | Lexer.Arrow -> Parser.ARROW
  | Lexer.Comma -> Parser.COMMA
  | Lexer.Semi_semi -> Parser.SEMI_SEMI
  | Lexer.Lparen -> Parser.LPAREN
  | Lexer.Rparen -> Parser.RPAREN
  | Lexer.Bar -> Parser.BAR
  | Lexer.Underscore -> Parser.UNDERSCORE
  | Lexer.Eof -> Parser.EOF

let set_positions lexbuf loc =
  let start_p =
    {
      Lexing.pos_fname = loc.file;
      pos_lnum = loc.start_line;
      pos_bol = 0;
      pos_cnum = loc.start_col;
    }
  in
  let end_p =
    {
      Lexing.pos_fname = loc.file;
      pos_lnum = loc.end_line;
      pos_bol = 0;
      pos_cnum = loc.end_col;
    }
  in
  lexbuf.Lexing.lex_start_p <- start_p;
  lexbuf.Lexing.lex_curr_p <- end_p

let syntax_error tok =
  let payload =
    match tok.Lexer.desc with
    | Lexer.Eof -> Error.Unexpected_end
    | desc -> Error.Unexpected_token (spell desc)
  in
  Error.make payload tok.Lexer.loc

let point filename =
  { file = filename; start_line = 1; start_col = 1; end_line = 1; end_col = 1 }

let run entry ~filename tokens =
  let remaining = ref tokens in
  let last = ref None in
  let lexbuf = Lexing.from_string "" in
  let lexer lexbuf =
    match !remaining with
    | tok :: rest ->
        remaining := rest;
        last := Some tok;
        set_positions lexbuf tok.Lexer.loc;
        menhir_token tok.Lexer.desc
    | [] ->
        let loc =
          match !last with Some tok -> tok.Lexer.loc | None -> point filename
        in
        let tok = { Lexer.desc = Lexer.Eof; loc } in
        last := Some tok;
        set_positions lexbuf loc;
        Parser.EOF
  in
  match entry lexer lexbuf with
  | ast -> Result.Ok ast
  | exception Parser.Error -> (
      match !last with
      | Some tok -> Result.Error (syntax_error tok)
      | None -> Result.Error (Error.make Error.Unexpected_end (point filename)))

let program ~filename source =
  Error.protect (point filename) (fun () ->
      match Lexer.lex ~filename source with
      | Result.Error err -> Result.Error err
      | Result.Ok tokens -> run Parser.program ~filename tokens)

let expr ~filename source =
  Error.protect (point filename) (fun () ->
      match Lexer.lex ~filename source with
      | Result.Error err -> Result.Error err
      | Result.Ok tokens -> run Parser.sole_expr ~filename tokens)
