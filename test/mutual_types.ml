(** Stretch: mutually recursive type declarations. *)

let show_program source =
  match Minml.Parse.program ~filename:"test.mml" source with
  | Ok p -> print_endline (Minml.Pretty.program p)
  | Error err -> print_string (Minml.Error.render ~source err)

let check source =
  match Minml.Parse.program ~filename:"test.mml" source with
  | Error err -> print_string (Minml.Error.render ~source err)
  | Ok prog -> (
      match Minml.Infer.program prog with
      | Error err -> print_string (Minml.Error.render ~source err)
      | Ok (tys, warnings) ->
          List.iter
            (fun w -> print_string (Minml.Error.render_warning ~source w))
            warnings;
          List.iter (fun ty -> print_endline (Minml.Types.show ty)) tys)

let run source =
  match Minml.Parse.program ~filename:"test.mml" source with
  | Error err -> print_string (Minml.Error.render ~source err)
  | Ok prog -> (
      match Minml.Infer.program prog with
      | Error err -> print_string (Minml.Error.render ~source err)
      | Ok (_, warnings) -> (
          List.iter
            (fun w -> print_string (Minml.Error.render_warning ~source w))
            warnings;
          match Minml.Eval.program prog with
          | Error err -> print_string (Minml.Error.render ~source err)
          | Ok values ->
              List.iter (fun v -> print_endline (Minml.Pretty.value v)) values))

let%expect_test "tree and forest syntax" =
  show_program
    {|
type 'a tree = Leaf | Node of 'a * 'a forest
and 'a forest = Empty | Cons of 'a tree * 'a forest
|};
  [%expect
    {|
    type 'a tree = Leaf | Node of 'a * 'a forest
    and 'a forest = Empty | Cons of 'a tree * 'a forest
    |}]

let%expect_test "tree forest types and eval" =
  check
    {|
type 'a tree = Leaf | Node of 'a * 'a forest
and 'a forest = Empty | Cons of 'a tree * 'a forest
let rec size_tree t =
  match t with
  | Leaf -> 0
  | Node (_, f) -> 1 + size_forest f
and size_forest f =
  match f with
  | Empty -> 0
  | Cons (t, r) -> size_tree t + size_forest r
in
size_tree
|};
  run
    {|
type 'a tree = Leaf | Node of 'a * 'a forest
and 'a forest = Empty | Cons of 'a tree * 'a forest
let rec size_tree t =
  match t with
  | Leaf -> 0
  | Node (_, f) -> 1 + size_forest f
and size_forest f =
  match f with
  | Empty -> 0
  | Cons (t, r) -> size_tree t + size_forest r
in
size_tree (Node (1, Cons (Leaf, Empty)))
|};
  [%expect {|
    '_a tree -> int
    1
    |}]

let%expect_test "even and odd" =
  check
    {|
type even = Zero | Succ_odd of odd
and odd = Succ_even of even
let rec is_even e =
  match e with
  | Zero -> true
  | Succ_odd o -> is_odd o
and is_odd o =
  match o with
  | Succ_even e -> is_even e
in
(is_even, is_odd)
|};
  run
    {|
type even = Zero | Succ_odd of odd
and odd = Succ_even of even
let rec is_even e =
  match e with
  | Zero -> true
  | Succ_odd o -> is_odd o
and is_odd o =
  match o with
  | Succ_even e -> is_even e
in
is_even (Succ_odd (Succ_even Zero))
|};
  [%expect {|
    (even -> bool) * (odd -> bool)
    true
    |}]

let%expect_test "missing case across mutual types" =
  check
    {|
type 'a tree = Leaf | Node of 'a * 'a forest
and 'a forest = Empty | Cons of 'a tree * 'a forest
fun t -> match t with Leaf -> 0
|};
  [%expect
    {|
    Warning: Non-exhaustive match at test.mml, line 4, characters 10-32
      4 | fun t -> match t with Leaf -> 0
                   ^^^^^^^^^^^^^^^^^^^^^^
      This pattern-match is not exhaustive.
      Missing pattern: Node (_, _)
    'a tree -> int
    |}]

let%expect_test "mutual type errors" =
  check {| type t = A and t = B |};
  check {|
type 'a tree = Leaf | Node of 'a * 'a forest
and forest = Empty
|};
  check {| type t = A and u = A |};
  check {|
type point = { x : int }
and box = { x : bool }
|};
  [%expect
    {|
    Error: Duplicate type at test.mml, line 1, characters 17-18
      1 |  type t = A and t = B
                          ^
      Type t is defined more than once in this group.
    Error: Wrong type-constructor arity at test.mml, line 2, characters 36-45
      2 | type 'a tree = Leaf | Node of 'a * 'a forest
                                             ^^^^^^^^^
      Type forest expects 0 arguments but was given 1.
    Error: Duplicate constructor at test.mml, line 1, characters 21-22
      1 |  type t = A and u = A
                              ^
      Constructor A is defined more than once.
    Error: Duplicate field at test.mml, line 3, characters 13-21
      3 | and box = { x : bool }
                      ^^^^^^^^
      Field x is defined more than once.
    |}]

let%expect_test "records in a mutual group" =
  check
    {|
type node = { value : int; kids : forest }
and forest = Empty | Cons of node * forest
fun n -> n.value
|};
  [%expect {| node -> int |}]
