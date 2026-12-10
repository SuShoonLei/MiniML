(** Snapshot tests for Menhir per-state syntax messages. *)

open Minml

let show source =
  match Parse.program ~filename:"test.mml" source with
  | Ok _ -> print_endline "UNEXPECTED: parsed successfully"
  | Error err -> print_string (Error.render ~source err)

let%expect_test "missing then after if condition" =
  show "if true 1 else 2";
  [%expect
    {|
    Error: Syntax error at test.mml, line 1, characters 11-15
      1 | if true 1 else 2
                    ^^^^
      Expected `then` after the condition of `if`.
    |}]

let%expect_test "missing else after then branch" =
  show "if true then 1";
  [%expect
    {|
    Error: Syntax error at test.mml, line 1, characters 15-15
      1 | if true then 1
                        ^
      Expected `else` after the `then` branch of `if`.
    |}]

let%expect_test "missing in after let bindings" =
  show "let x = 1 in";
  [%expect
    {|
    Error: Syntax error at test.mml, line 1, characters 13-13
      1 | let x = 1 in
                      ^
      Expected an expression.
    |}]

let%expect_test "fun without a parameter" =
  show "fun -> x";
  [%expect
    {|
    Error: Syntax error at test.mml, line 1, characters 5-7
      1 | fun -> x
              ^^
      Expected a parameter name after `fun`.
    |}]

let%expect_test "empty match after with" =
  show "match x with";
  [%expect
    {|
    Error: Syntax error at test.mml, line 1, characters 13-13
      1 | match x with
                      ^
      Expected a match arm after `with`.
    |}]

let%expect_test "stray bar in match" =
  show "match x with |";
  [%expect
    {|
    Error: Syntax error at test.mml, line 1, characters 15-15
      1 | match x with |
                        ^
      Expected a pattern after `|` in a match.
    |}]

let%expect_test "unclosed parenthesis" =
  show "f (1";
  [%expect
    {|
    Error: Syntax error at test.mml, line 1, characters 5-5
      1 | f (1
              ^
      Expected `)` to close the parenthesis.
    |}]

let%expect_test "dangling operator" =
  show "1 +";
  [%expect
    {|
    Error: Syntax error at test.mml, line 1, characters 4-4
      1 | 1 +
             ^
      Expected an expression.
    |}]

let%expect_test "type declaration missing name" =
  show "type = Nil";
  [%expect
    {|
    Error: Syntax error at test.mml, line 1, characters 6-7
      1 | type = Nil
               ^
      Expected a type definition after `type`.
    |}]

let%expect_test "type declaration empty body" =
  show "type t =";
  [%expect
    {|
    Error: Syntax error at test.mml, line 1, characters 9-9
      1 | type t =
                  ^
      Expected constructors or a record type.
    |}]

let%expect_test "type declaration leading bar" =
  show "type t = | Nil";
  [%expect
    {|
    Error: Syntax error at test.mml, line 1, characters 10-11
      1 | type t = | Nil
                   ^
      Expected constructors or a record type.
    |}]

let%expect_test "unclosed record" =
  show "{ x = 1";
  [%expect
    {|
    Error: Syntax error at test.mml, line 1, characters 8-8
      1 | { x = 1
                 ^
      Expected `}` to close the record, or `;` between fields.
    |}]

let%expect_test "let without a binding name" =
  show "let = 1";
  [%expect
    {|
    Error: Syntax error at test.mml, line 1, characters 5-6
      1 | let = 1
              ^
      Expected a binding after `let`.
    |}]

let%expect_test "stray double semicolon" =
  show "1 ;; ;;";
  [%expect
    {|
    Error: Syntax error at test.mml, line 1, characters 6-8
      1 | 1 ;; ;;
               ^^
      Expected a declaration or the end of input.
    |}]

let%expect_test "match arm missing expression after arrow" =
  show "match x with A ->";
  [%expect
    {|
    Error: Syntax error at test.mml, line 1, characters 18-18
      1 | match x with A ->
                           ^
      Expected an expression after `->` in a match arm.
    |}]
