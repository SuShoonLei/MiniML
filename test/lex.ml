open Minml.Lexer

let text = function
  | Int n -> "int " ^ string_of_int n
  | Bool true -> "true"
  | Bool false -> "false"
  | Ident s -> "ident " ^ s
  | Constr s -> "constr " ^ s
  | Tyvar s -> "tyvar " ^ s
  | Let -> "let"
  | Rec -> "rec"
  | In -> "in"
  | Fun -> "fun"
  | If -> "if"
  | Then -> "then"
  | Else -> "else"
  | Match -> "match"
  | With -> "with"
  | Type -> "type"
  | Of -> "of"
  | And -> "and"
  | Mod -> "mod"
  | Plus -> "+"
  | Minus -> "-"
  | Star -> "*"
  | Slash -> "/"
  | Eq -> "="
  | Ne -> "<>"
  | Lt -> "<"
  | Le -> "<="
  | Gt -> ">"
  | Ge -> ">="
  | And_op -> "&&"
  | Or_op -> "||"
  | Arrow -> "->"
  | Comma -> ","
  | Semi -> ";"
  | Semi_semi -> ";;"
  | Dot -> "."
  | Colon -> ":"
  | Colon_eq -> ":="
  | Bang -> "!"
  | Lbrace -> "{"
  | Rbrace -> "}"
  | Lparen -> "("
  | Rparen -> ")"
  | Bar -> "|"
  | Underscore -> "_"
  | Eof -> "eof"

let show tok =
  let loc = tok.loc in
  if loc.start_line = loc.end_line then
    Printf.sprintf "%s:%d:%d+%d %s" loc.file loc.start_line loc.start_col
      (loc.end_col - loc.start_col)
      (text tok.desc)
  else
    Printf.sprintf "%s:%d:%d-%d:%d %s" loc.file loc.start_line loc.start_col
      loc.end_line loc.end_col (text tok.desc)

let lex source =
  match lex ~filename:"test.mml" source with
  | Ok tokens -> List.iter (fun tok -> print_endline (show tok)) tokens
  | Error err -> print_string (Minml.Error.render ~source err)

let%expect_test "keywords, names, and punctuation" =
  let words =
    [
      "let";
      "rec";
      "and";
      "in";
      "fun";
      "if";
      "then";
      "else";
      "match";
      "with";
      "type";
      "of";
      "true";
      "false";
      "not";
      "int";
      "bool";
      "unit";
      "'a";
      "'b1";
      "Nil";
      "Cons";
      "0";
      "42";
      "+";
      "-";
      "*";
      "/";
      "mod";
      "=";
      "<>";
      "<";
      "<=";
      ">";
      ">=";
      "&&";
      "||";
      "->";
      ",";
      ";;";
      "(";
      ")";
      "|";
      "_";
    ]
  in
  lex (String.concat "\n" words ^ "\n");
  [%expect
    {|
    test.mml:1:1+3 let
    test.mml:2:1+3 rec
    test.mml:3:1+3 and
    test.mml:4:1+2 in
    test.mml:5:1+3 fun
    test.mml:6:1+2 if
    test.mml:7:1+4 then
    test.mml:8:1+4 else
    test.mml:9:1+5 match
    test.mml:10:1+4 with
    test.mml:11:1+4 type
    test.mml:12:1+2 of
    test.mml:13:1+4 true
    test.mml:14:1+5 false
    test.mml:15:1+3 ident not
    test.mml:16:1+3 ident int
    test.mml:17:1+4 ident bool
    test.mml:18:1+4 ident unit
    test.mml:19:1+2 tyvar 'a
    test.mml:20:1+3 tyvar 'b1
    test.mml:21:1+3 constr Nil
    test.mml:22:1+4 constr Cons
    test.mml:23:1+1 int 0
    test.mml:24:1+2 int 42
    test.mml:25:1+1 +
    test.mml:26:1+1 -
    test.mml:27:1+1 *
    test.mml:28:1+1 /
    test.mml:29:1+3 mod
    test.mml:30:1+1 =
    test.mml:31:1+2 <>
    test.mml:32:1+1 <
    test.mml:33:1+2 <=
    test.mml:34:1+1 >
    test.mml:35:1+2 >=
    test.mml:36:1+2 &&
    test.mml:37:1+2 ||
    test.mml:38:1+2 ->
    test.mml:39:1+1 ,
    test.mml:40:1+2 ;;
    test.mml:41:1+1 (
    test.mml:42:1+1 )
    test.mml:43:1+1 |
    test.mml:44:1+1 _
    test.mml:45:1+0 eof
    |}]

let%expect_test "nested comments and positions across lines" =
  lex "let x =\n  (* a (* b *) c *) 1\n";
  [%expect
    {|
    test.mml:1:1+3 let
    test.mml:1:5+1 ident x
    test.mml:1:7+1 =
    test.mml:2:21+1 int 1
    test.mml:3:1+0 eof
    |}]

let%expect_test "line breaks are LF or CRLF" =
  lex "let\r\n  x\r\n";
  [%expect
    {|
    test.mml:1:1+3 let
    test.mml:2:3+1 ident x
    test.mml:3:1+0 eof
    |}]

let%expect_test "unterminated comment" =
  lex "(* hello\n";
  lex "(* (* *)";
  [%expect
    {|
    Error: Lex error at test.mml, lines 1-2, characters 1-1
      1 | (* hello
          ^^^^^^^^
      This comment is not closed.
    Error: Lex error at test.mml, line 1, characters 1-9
      1 | (* (* *)
          ^^^^^^^^
      This comment is not closed.
    |}]

let%expect_test "illegal character" =
  lex "let @";
  lex "1 + λ";
  lex "\"hi\"";
  [%expect
    {|
    Error: Lex error at test.mml, line 1, characters 5-6
      1 | let @
              ^
      Invalid character: @
    Error: Lex error at test.mml, line 1, characters 5-6
      1 | 1 + λ
              ^
      Invalid character: λ
    Error: Lex error at test.mml, line 1, characters 1-2
      1 | "hi"
          ^
      Invalid character: "
    |}]

let%expect_test "integer overflow is an error" =
  lex "99999999999999999999";
  [%expect
    {|
    Error: Invalid integer at test.mml, line 1, characters 1-21
      1 | 99999999999999999999
          ^^^^^^^^^^^^^^^^^^^^
      Integer 99999999999999999999 does not fit in a 63-bit int.
    |}]
