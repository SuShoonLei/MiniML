open Minml

let show_expr source =
  match Parse.expr ~filename:"test.mml" source with
  | Ok e -> print_endline (Pretty.expr e)
  | Error err -> print_string (Error.render ~source err)

let show_program source =
  match Parse.program ~filename:"test.mml" source with
  | Ok p -> print_endline (Pretty.program p)
  | Error err -> print_string (Error.render ~source err)

let span (loc : Syntax.location) =
  Printf.sprintf "%d:%d-%d:%d" loc.start_line loc.start_col loc.end_line
    loc.end_col

let%expect_test "multiplication binds tighter than addition" =
  show_expr "1 + 2 * 3";
  [%expect {| (1 + (2 * 3)) |}]

let%expect_test "addition and subtraction associate to the left" =
  show_expr "1 - 2 - 3";
  show_expr "(1 + 2) * 3";
  show_expr "1 + 2 < 3 * 4";
  show_expr "true || false && false";
  [%expect
    {|
    ((1 - 2) - 3)
    ((1 + 2) * 3)
    ((1 + 2) < (3 * 4))
    (true || (false && false))
    |}]

let%expect_test "application associates to the left" =
  show_expr "f a b";
  show_expr "not true";
  [%expect {|
    ((f a) b)
    (not true)
    |}]

let%expect_test "a bar belongs to the nearest match" =
  show_expr "match x with | A -> match y with | B -> 1 | C -> 2 | D -> 3";
  show_expr "match x with | A -> (match y with | B -> 1) | C -> 2";
  [%expect
    {|
    (match x with | A -> (match y with | B -> 1 | C -> 2 | D -> 3))
    (match x with | A -> (match y with | B -> 1) | C -> 2)
    |}]

let%expect_test "let rec and" =
  show_program "let rec f x = f x and g y = y";
  [%expect {| let rec f x = (f x) and g y = y |}]

let%expect_test "type declaration" =
  show_program "type 'a list = Nil | Cons of 'a * 'a list";
  show_program "type t = Pair of (int * bool)";
  show_program "type t = Fun of int -> int -> bool";
  [%expect
    {|
    type 'a list = Nil | Cons of 'a * 'a list
    type t = Pair of (int * bool)
    type t = Fun of int -> int -> bool
    |}]

let%expect_test "unary minus" =
  show_expr "-1";
  show_expr "-x";
  show_expr "-1 + 2";
  show_expr "1 * -2";
  show_expr "- f x";
  [%expect
    {|
    (-1)
    (-x)
    ((-1) + 2)
    (1 * (-2))
    (-(f x))
    |}]

let%expect_test "several parameters stay on one fun or let" =
  show_expr "fun x y -> x";
  show_program "let f x y = x";
  show_program "let x = 1";
  show_expr "let x = 1 in x";
  [%expect
    {|
    (fun x y -> x)
    let f x y = x
    let x = 1
    (let x = 1 in x)
    |}]

let%expect_test "spans cover every node of 1+2" =
  match Parse.expr ~filename:"test.mml" "1+2" with
  | Error err -> print_string (Error.render ~source:"1+2" err)
  | Ok e ->
      (match e.value with
      | Syntax.EBinop (left, op, right) ->
          Printf.printf "expr %s\n" (span e.loc);
          Printf.printf "+ %s\n" (span op.loc);
          Printf.printf "left %s\n" (span left.loc);
          Printf.printf "right %s\n" (span right.loc)
      | _ -> print_endline "not a binop");
      [%expect
        {|
    expr 1:1-1:4
    + 1:2-1:3
    left 1:1-1:2
    right 1:3-1:4
    |}]

let%expect_test "let = 1" =
  show_program "let = 1";
  [%expect
    {|
    Error: Syntax error at test.mml, line 1, characters 5-6
      1 | let = 1
              ^
      Expected a binding after `let`.
    |}]

let%expect_test "if without else" =
  show_expr "if true then 1";
  [%expect
    {|
    Error: Syntax error at test.mml, line 1, characters 15-15
      1 | if true then 1
                        ^
      Expected `else` after the `then` branch of `if`.
    |}]

let%expect_test "chained comparison" =
  show_expr "1 < 2 < 3";
  [%expect
    {|
    Error: Syntax error at test.mml, line 1, characters 7-8
      1 | 1 < 2 < 3
                ^
      A comparison cannot be chained; use parentheses or Boolean connectives.
    |}]

let%expect_test "fun without a parameter" =
  show_expr "fun -> x";
  [%expect
    {|
    Error: Syntax error at test.mml, line 1, characters 5-7
      1 | fun -> x
              ^^
      Expected a parameter name after `fun`.
    |}]

let%expect_test "dangling operator" =
  show_expr "(1 + )";
  [%expect
    {|
    Error: Syntax error at test.mml, line 1, characters 6-7
      1 | (1 + )
               ^
      Expected an expression.
    |}]

let%expect_test "match without an arm" =
  show_expr "match x with";
  [%expect
    {|
    Error: Syntax error at test.mml, line 1, characters 13-13
      1 | match x with
                      ^
      Expected a match arm after `with`.
    |}]

let%expect_test "a lex error is not turned into a syntax error" =
  show_expr "1 + @";
  [%expect
    {|
    Error: Lex error at test.mml, line 1, characters 5-6
      1 | 1 + @
              ^
      Invalid character: @
    |}]
