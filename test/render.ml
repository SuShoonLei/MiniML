open Minml.Error

let at start_line start_col end_line end_col : Minml.Syntax.location =
  { file = "test.mml"; start_line; start_col; end_line; end_col }

let show payload source sl sc el ec =
  print_string (render ~source (make payload (at sl sc el ec)))

let show_warning issue source sl sc el ec =
  print_string (render_warning ~source { loc = at sl sc el ec; issue })

let kind_name = function
  | Lex_error -> "Lex_error"
  | Syntax_error -> "Syntax_error"
  | Type_error -> "Type_error"
  | Pattern_error -> "Pattern_error"
  | Runtime_error -> "Runtime_error"
  | Internal_error -> "Internal_error"

let%expect_test "kind follows the payload" =
  let point = at 1 1 1 2 in
  let show_kind payload = print_endline (kind_name (make payload point).kind) in
  show_kind (Invalid_character "@");
  show_kind Unexpected_end;
  show_kind Infinite_type;
  show_kind (Duplicate_binding "x");
  show_kind (Match_issue Redundant_arm);
  show_kind Division_by_zero;
  show_kind Applied_non_function;
  [%expect
    {|
    Lex_error
    Syntax_error
    Type_error
    Type_error
    Pattern_error
    Runtime_error
    Internal_error
    |}]

let%expect_test "type mismatch" =
  show
    (Type_mismatch { actual = "int"; expected = "'a -> 'b" })
    "\n\n\n  map 5 Nil" 4 6 4 7;
  [%expect
    {|
    Error: Type mismatch at test.mml, line 4, characters 6-7
      4 |   map 5 Nil
               ^
      This expression has type int
      but an expression of type 'a -> 'b was expected
    |}]

let%expect_test "caret covers the whole span" =
  show
    (Type_mismatch { actual = "int"; expected = "'a -> 'b" })
    "\n\n\n  map 5 Nil" 4 3 4 6;
  [%expect
    {|
    Error: Type mismatch at test.mml, line 4, characters 3-6
      4 |   map 5 Nil
            ^^^
      This expression has type int
      but an expression of type 'a -> 'b was expected
    |}]

let%expect_test "unbound value with a suggestion" =
  show
    (Unbound { sort = Value; name = "foz"; suggestion = Some "foo" })
    "foz\n" 1 1 1 4;
  [%expect
    {|
    Error: Unbound value at test.mml, line 1, characters 1-4
      1 | foz
          ^^^
      Unbound value foz
      Did you mean foo?
    |}]

let%expect_test "unbound constructor without a suggestion" =
  show
    (Unbound { sort = Constructor; name = "Nul"; suggestion = None })
    "Nul\n" 1 1 1 4;
  [%expect
    {|
    Error: Unbound constructor at test.mml, line 1, characters 1-4
      1 | Nul
          ^^^
      Unbound constructor Nul
    |}]

let%expect_test "unbound type" =
  show
    (Unbound { sort = Type_name; name = "lsit"; suggestion = Some "list" })
    "lsit\n" 1 1 1 5;
  [%expect
    {|
    Error: Unbound type at test.mml, line 1, characters 1-5
      1 | lsit
          ^^^^
      Unbound type lsit
      Did you mean list?
    |}]

let%expect_test "infinite type across several lines" =
  show Infinite_type "fun x ->\n  x x\n" 1 1 2 6;
  [%expect
    {|
    Error: Infinite type at test.mml, lines 1-2, characters 1-6
      1 | fun x ->
          ^^^^^^^^
      This expression has an infinite type.
    |}]

let%expect_test "lex error when the line is missing" =
  show (Invalid_character "@") "" 2 1 2 2;
  [%expect
    {|
    Error: Lex error at test.mml, line 2, characters 1-2
      (no source line 2)
      Invalid character: @
    |}]

let%expect_test "unterminated comment" =
  show Unterminated_comment "(* hi" 1 1 1 6;
  [%expect
    {|
    Error: Lex error at test.mml, line 1, characters 1-6
      1 | (* hi
          ^^^^^
      This comment is not closed.
    |}]

let%expect_test "syntax error" =
  show (Unexpected_token "let") "let\n" 1 1 1 4;
  show Unexpected_end "1 +\n" 1 3 1 4;
  [%expect
    {|
    Error: Syntax error at test.mml, line 1, characters 1-4
      1 | let
          ^^^
      Unexpected token: let
    Error: Syntax error at test.mml, line 1, characters 3-4
      1 | 1 +
            ^
      Unexpected end of input.
    |}]

let%expect_test "type constructor arity" =
  show
    (Bad_type_arity { name = "list"; expected = 1; actual = 2 })
    "list\n" 1 1 1 5;
  show
    (Bad_type_arity { name = "pair"; expected = 2; actual = 0 })
    "pair\n" 1 1 1 5;
  [%expect
    {|
    Error: Wrong type-constructor arity at test.mml, line 1, characters 1-5
      1 | list
          ^^^^
      Type list expects 1 argument but was given 2.
    Error: Wrong type-constructor arity at test.mml, line 1, characters 1-5
      1 | pair
          ^^^^
      Type pair expects 2 arguments but was given 0.
    |}]

let%expect_test "duplicate constructor and pattern variable" =
  show (Duplicate_constructor "Cons") "Cons\n" 1 1 1 5;
  show (Duplicate_binding "x") "(x, x)\n" 1 2 1 3;
  [%expect
    {|
    Error: Duplicate constructor at test.mml, line 1, characters 1-5
      1 | Cons
          ^^^^
      Constructor Cons is defined more than once.
    Error: Duplicate pattern variable at test.mml, line 1, characters 2-3
      1 | (x, x)
           ^
      Variable x is bound twice in this pattern.
    |}]

let%expect_test "pattern errors" =
  show (Match_issue (Non_exhaustive "Some _")) "match n with\n" 1 1 1 13;
  show (Match_issue Redundant_arm) "| None -> 0\n" 1 1 1 12;
  [%expect
    {|
    Error: Non-exhaustive match at test.mml, line 1, characters 1-13
      1 | match n with
          ^^^^^^^^^^^^
      This pattern-match is not exhaustive.
      Missing pattern: Some _
    Error: Redundant pattern at test.mml, line 1, characters 1-12
      1 | | None -> 0
          ^^^^^^^^^^^
      This match arm is redundant.
    |}]

let%expect_test "runtime errors keep the line across CRLF" =
  show Division_by_zero "\r\n1 / 0\r\n" 2 5 2 6;
  show Match_failure "\r\nmatch n with\r\n" 2 1 2 13;
  [%expect
    {|
    Error: Division by zero at test.mml, line 2, characters 5-6
      2 | 1 / 0
              ^
      Division by zero.
    Error: Match failure at test.mml, line 2, characters 1-13
      2 | match n with
          ^^^^^^^^^^^^
      Match failure.
    |}]

let%expect_test "internal errors name a type-checker bug" =
  show Applied_non_function "1 2\n" 1 1 1 2;
  show Bad_constructor_arity "Cons\n" 1 1 1 5;
  [%expect
    {|
    Error: Internal error at test.mml, line 1, characters 1-2
      1 | 1 2
          ^
      This is a type-checker bug: a non-function was applied.
    Error: Internal error at test.mml, line 1, characters 1-5
      1 | Cons
          ^^^^
      This is a type-checker bug: a constructor was applied with the wrong arity.
    |}]

let%expect_test "a column past the end of the line still points at it" =
  show (Invalid_character "?") "hi\n" 1 10 1 12;
  [%expect
    {|
    Error: Lex error at test.mml, line 1, characters 10-12
      1 | hi
            ^
      Invalid character: ?
    |}]

let%expect_test "columns count code points" =
  show (Invalid_character "λ") "aλb\n" 1 2 1 3;
  [%expect
    {|
    Error: Lex error at test.mml, line 1, characters 2-3
      1 | aλb
           ^
      Invalid character: λ
    |}]

let%expect_test "non-exhaustive match warning" =
  show_warning (Non_exhaustive "None") "match n with\n" 1 1 1 13;
  [%expect
    {|
    Warning: Non-exhaustive match at test.mml, line 1, characters 1-13
      1 | match n with
          ^^^^^^^^^^^^
      This pattern-match is not exhaustive.
      Missing pattern: None
    |}]

let%expect_test "redundant arm warning" =
  show_warning Redundant_arm "| _ -> 1\n" 1 1 1 9;
  [%expect
    {|
    Warning: Redundant pattern at test.mml, line 1, characters 1-9
      1 | | _ -> 1
          ^^^^^^^^
      This match arm is redundant.
    |}]
