let check source =
  match Minml.Parse.program ~filename:"test.mml" source with
  | Error err -> print_string (Minml.Error.render ~source err)
  | Ok prog -> (
      match Minml.Infer.program prog with
      | Error err -> print_string (Minml.Error.render ~source err)
      | Ok (tys, _) ->
          List.iter (fun ty -> print_endline (Minml.Types.show ty)) tys)

let run source =
  match Minml.Parse.program ~filename:"test.mml" source with
  | Error err -> print_string (Minml.Error.render ~source err)
  | Ok prog -> (
      match Minml.Eval.program prog with
      | Error err -> print_string (Minml.Error.render ~source err)
      | Ok values ->
          List.iter (fun v -> print_endline (Minml.Pretty.value v)) values)

let%expect_test "tuples" =
  check "(1, true)";
  check "match (1, true) with (n, b) -> if b then n else 0";
  [%expect {|
    int * bool
    int
    |}]

let%expect_test "a parametric recursive tree" =
  check
    {|
type 'a tree = Leaf | Node of 'a tree * 'a * 'a tree
let rec depth t =
  match t with
  | Leaf -> 0
  | Node (left, _, right) ->
      let dl = depth left in
      let dr = depth right in
      if dl > dr then dl + 1 else dr + 1
in
depth
|};
  [%expect {| '_a tree -> int |}]

let%expect_test "map" =
  check
    {|
type 'a list = Nil | Cons of 'a * 'a list
let rec map f xs =
  match xs with
  | Nil -> Nil
  | Cons (x, r) -> Cons (f x, map f r)
in
map
|};
  [%expect {| ('_a -> '_b) -> '_a list -> '_b list |}]

let%expect_test "constructors are instantiated at each use" =
  check
    {|
type 'a list = Nil | Cons of 'a * 'a list
(Cons (1, Nil), Cons (true, Nil))
|};
  check
    {|
type 'a list = Nil | Cons of 'a * 'a list
match Cons (1, Nil) with Cons (x, _) -> x
|};
  [%expect {|
    int list * bool list
    int
    |}]

let%expect_test "two type parameters" =
  check {|
type ('a, 'b) pair = Pair of 'a * 'b
fun x -> fun y -> Pair (x, y)
|};
  [%expect {| 'a -> 'b -> ('a, 'b) pair |}]

let%expect_test "literal and wildcard patterns" =
  check "match 1 with 1 -> true | _ -> false";
  check "match true with false -> 0 | true -> 1";
  [%expect {|
    bool
    int
    |}]

let%expect_test "match arms share a result type" =
  check "match true with true -> 1 | false -> false";
  [%expect
    {|
    Error: Type mismatch at test.mml, line 1, characters 38-43
      1 | match true with true -> 1 | false -> false
                                               ^^^^^
      This expression has type bool
      but an expression of type int was expected
    |}]

let%expect_test "a pattern variable bound twice" =
  check "match (1, 2) with (x, x) -> x";
  [%expect
    {|
    Error: Duplicate pattern variable at test.mml, line 1, characters 23-24
      1 | match (1, 2) with (x, x) -> x
                                ^
      Variable x is bound twice in this pattern.
    |}]

let%expect_test "rejected declarations and names" =
  check {|
type 'a list = Nil | Cons of 'a * 'a list;;
type t = A of list
|};
  check "type t = A | A";
  check "type t = A of foo";
  check "type 'a t = A of 'b";
  check "Nil";
  check "missing";
  [%expect
    {|
    Error: Wrong type-constructor arity at test.mml, line 3, characters 15-19
      3 | type t = A of list
                        ^^^^
      Type list expects 1 argument but was given 0.
    Error: Duplicate constructor at test.mml, line 1, characters 14-15
      1 | type t = A | A
                       ^
      Constructor A is defined more than once.
    Error: Unbound type at test.mml, line 1, characters 15-18
      1 | type t = A of foo
                        ^^^
      Unbound type foo
    Error: Unbound type at test.mml, line 1, characters 18-20
      1 | type 'a t = A of 'b
                           ^^
      Unbound type 'b
      Did you mean 'a?
    Error: Unbound constructor at test.mml, line 1, characters 1-4
      1 | Nil
          ^^^
      Unbound constructor Nil
    Error: Unbound value at test.mml, line 1, characters 1-8
      1 | missing
          ^^^^^^^
      Unbound value missing
    |}]

let%expect_test "trees and tuples evaluate" =
  run
    {|
type 'a tree = Leaf | Node of 'a tree * 'a * 'a tree
let rec size t =
  match t with
  | Leaf -> 0
  | Node (left, _, right) -> size left + 1 + size right
in
size (Node (Leaf, 1, Node (Leaf, 2, Leaf)))
|};
  run "(1, true)";
  run "match 1 with 0 -> 0";
  [%expect
    {|
    2
    (1, true)
    Error: Match failure at test.mml, line 1, characters 1-20
      1 | match 1 with 0 -> 0
          ^^^^^^^^^^^^^^^^^^^
      Match failure.
    |}]
