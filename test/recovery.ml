(** Error recovery: several syntax errors, lex skips, and no hang on garbage. *)

open Minml

let show_recovering source =
  let decls, errors = Parse.program_recovering ~filename:"test.mml" source in
  List.iter (fun err -> print_string (Error.render ~source err)) errors;
  if decls = [] then print_endline "(no declarations)"
  else print_endline ("partial:\n" ^ Pretty.program decls)

let%expect_test "three syntax errors in three declarations" =
  show_recovering {|
let = 1
let x = if true 1 else 2
type = Nil
|};
  [%expect
    {|
    Error: Syntax error at test.mml, line 2, characters 5-6
      2 | let = 1
              ^
      Expected a binding after `let`.
    Error: Syntax error at test.mml, line 3, characters 19-23
      3 | let x = if true 1 else 2
                            ^^^^
      Expected `then` after the condition of `if`.
    Error: Syntax error at test.mml, line 4, characters 6-7
      4 | type = Nil
               ^
      Expected a type definition after `type`.
    (no declarations)
    |}]

let%expect_test "error on the last line" =
  show_recovering "let x = 1\nlet y = 1 +";
  [%expect
    {|
    Error: Syntax error at test.mml, line 2, characters 11-12
      2 | let y = 1 +
                    ^
      Expected an expression.
    partial:
    let x = 1
    |}]

let%expect_test "error in the first declaration then valid ones" =
  show_recovering "let = 1\nlet y = 2\nlet z = 3";
  [%expect
    {|
    Error: Syntax error at test.mml, line 1, characters 5-6
      1 | let = 1
              ^
      Expected a binding after `let`.
    partial:
    let y = 2
    let z = 3
    |}]

let%expect_test "illegal character is reported and skipped" =
  show_recovering "1 + @ 2\nlet x = 3";
  [%expect
    {|
    Error: Lex error at test.mml, line 1, characters 5-6
      1 | 1 + @ 2
              ^
      Invalid character: @
    partial:
    (1 + 2)
    let x = 3
    |}]

let%expect_test "CLI reports all three and skips type checking" =
  let source = "let = 1\nlet x = if true 1 else 2\ntype = Nil\nlet ok = true" in
  let answer = Session.check_source Session.default ~filename:"t.mml" source in
  Printf.printf "status %d\n%s" answer.status answer.stderr;
  [%expect
    {|
    status 1
    Error: Syntax error at t.mml, line 1, characters 5-6
      1 | let = 1
              ^
      Expected a binding after `let`.
    Error: Syntax error at t.mml, line 2, characters 19-23
      2 | let x = if true 1 else 2
                            ^^^^
      Expected `then` after the condition of `if`.
    Error: Syntax error at t.mml, line 3, characters 6-7
      3 | type = Nil
               ^
      Expected a type definition after `type`.
    |}]

let%expect_test "garbage input terminates with a capped error list" =
  let junk =
    String.init 400 (fun i ->
        match i mod 7 with
        | 0 -> '@'
        | 1 -> '|'
        | 2 -> '{'
        | 3 -> '}'
        | 4 -> '+'
        | 5 -> '\n'
        | _ -> "let".[i mod 3])
  in
  let _decls, errors = Parse.program_recovering ~filename:"g.mml" junk in
  Printf.printf "errors %d\n" (List.length errors);
  assert (List.length errors <= 20);
  [%expect {| errors 20 |}]

(* A valid file whose [let ... in] chain starts at column 1 must not be cut
   into chunks. This was rejected before recovery tried a whole-file parse. *)
let%expect_test "a column-1 let chain that parses is not split" =
  show_recovering "let x = 1 in\nlet y = 2 in\nx + y\n";
  let _, errors =
    Parse.program_recovering ~filename:"t.mml"
      "let x = 1 in\nlet y = 2 in\nx + y\n"
  in
  Printf.printf "errors %d\n" (List.length errors);
  [%expect
    {|
    partial:
    (let x = 1 in (let y = 2 in (x + y)))
    errors 0
    |}]

(* Known limitation: once a file has a real error, a column-1 [let ... in] is
   cut at the inner [let], so the first error below is spurious. *)
let%expect_test "a chain with a real error is cut at the inner let" =
  show_recovering "let x = 1 in\nlet y = in\nx + y\n";
  [%expect
    {|
    Error: Syntax error at test.mml, line 1, characters 11-13
      1 | let x = 1 in
                    ^^
      Expected an expression.
    Error: Syntax error at test.mml, line 2, characters 9-11
      2 | let y = in
                  ^^
      Expected an expression.
    (no declarations)
    |}]
