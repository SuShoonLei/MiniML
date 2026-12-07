let run source =
  match Minml.Parse.program ~filename:"test.mml" source with
  | Error err -> print_string (Minml.Error.render ~source err)
  | Ok prog -> (
      match Minml.Eval.program prog with
      | Error err -> print_string (Minml.Error.render ~source err)
      | Ok values ->
          List.iter (fun v -> print_endline (Minml.Pretty.value v)) values)

let%expect_test "factorial" =
  run {|
let rec fact n = if n = 0 then 1 else n * fact (n - 1);;
fact 10
|};
  [%expect {| 3628800 |}]

let%expect_test "fib" =
  run
    {|
let rec fib n = if n <= 1 then n else fib (n - 1) + fib (n - 2) in
fib 10
|};
  [%expect {| 55 |}]

let%expect_test "closures" =
  run {|
let x = 1 in
let f y = x + y in
let x = 40 in
f 2
|};
  run {|
let add x y = x + y in
let add3 = add 3 in
add3 4
|};
  run
    {|
let rec even n = if n = 0 then true else odd (n - 1)
    and odd n = if n = 0 then false else even (n - 1) in
even 6
|};
  run {| fun x -> x |};
  [%expect {|
    3
    7
    true
    <fun>
    |}]

let%expect_test "constructors and match" =
  run
    {|
type 'a list = Nil | Cons of 'a * 'a list
let rec length xs =
  match xs with
  | Nil -> 0
  | Cons (_, rest) -> 1 + length rest
in
length (Cons (1, Cons (2, Nil)))
|};
  [%expect {| 2 |}]

let%expect_test "a tail-recursive loop of ten million steps" =
  run
    {|
let rec loop n =
  if n = 0 then 0
  else
    let m = n - 1 in
    loop m
in
loop 10000000
|};
  [%expect {| 0 |}]

let%expect_test "division by zero" =
  run "1 / 0";
  [%expect
    {|
    Error: Division by zero at test.mml, line 1, characters 3-4
      1 | 1 / 0
            ^
      Division by zero.
    |}]

let%expect_test "match failure" =
  run "match false with true -> 1";
  [%expect
    {|
    Error: Match failure at test.mml, line 1, characters 1-27
      1 | match false with true -> 1
          ^^^^^^^^^^^^^^^^^^^^^^^^^^
      Match failure.
    |}]

let%expect_test "applying a non-function" =
  run "1 2";
  [%expect
    {|
    Error: Internal error at test.mml, line 1, characters 1-4
      1 | 1 2
          ^^^
      This is a type-checker bug: a non-function was applied.
    |}]

let%expect_test "constructor arity" =
  run {|
type t = A
A 1
|};
  [%expect
    {|
    Error: Internal error at test.mml, line 3, characters 1-4
      3 | A 1
          ^^^
      This is a type-checker bug: a constructor was applied with the wrong arity.
    |}]

let%expect_test "&& does not evaluate a discarded operand" =
  run "false && 1 / 0";
  [%expect {| false |}]
