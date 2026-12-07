(** Pattern-match warnings, and a check that usefulness agrees with enumeration.
*)

let show source =
  match Minml.Parse.program ~filename:"test.mml" source with
  | Error err -> print_string (Minml.Error.render ~source err)
  | Ok prog -> (
      match Minml.Infer.program prog with
      | Error err -> print_string (Minml.Error.render ~source err)
      | Ok (_, warnings) ->
          List.iter
            (fun warning ->
              print_string (Minml.Error.render_warning ~source warning))
            warnings)

let%expect_test "list match missing Nil" =
  show
    {|
type 'a list = Nil | Cons of 'a * 'a list
let f xs = match xs with Cons (_, _) -> 1
|};
  [%expect
    {|
    Warning: Non-exhaustive match at test.mml, line 3, characters 12-42
      3 | let f xs = match xs with Cons (_, _) -> 1
                     ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
      This pattern-match is not exhaustive.
      Missing pattern: Nil
    |}]

let%expect_test "tree match missing Leaf" =
  show
    {|
type 'a tree = Leaf | Node of 'a tree * 'a * 'a tree
let f t = match t with Node (Leaf, _, _) -> 0
|};
  [%expect
    {|
    Warning: Non-exhaustive match at test.mml, line 3, characters 11-46
      3 | let f t = match t with Node (Leaf, _, _) -> 0
                    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
      This pattern-match is not exhaustive.
      Missing pattern: Leaf
    |}]

let%expect_test "tree match missing a nested Node" =
  show
    {|
type 'a tree = Leaf | Node of 'a tree * 'a * 'a tree
let f t = match t with Leaf -> 0 | Node (Leaf, _, _) -> 1
|};
  [%expect
    {|
    Warning: Non-exhaustive match at test.mml, line 3, characters 11-58
      3 | let f t = match t with Leaf -> 0 | Node (Leaf, _, _) -> 1
                    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
      This pattern-match is not exhaustive.
      Missing pattern: Node (Node (_, _, _), _, Leaf)
    |}]

let%expect_test "arm after a wildcard is redundant" =
  show
    {|
type 'a list = Nil | Cons of 'a * 'a list
let f xs = match xs with _ -> 0 | Nil -> 1
|};
  [%expect
    {|
    Warning: Redundant pattern at test.mml, line 3, characters 35-38
      3 | let f xs = match xs with _ -> 0 | Nil -> 1
                                            ^^^
      This match arm is redundant.
    |}]

let%expect_test "int literals" =
  show {|
let f n = match n with 0 -> 1 | 1 -> 2
|};
  [%expect
    {|
    Warning: Non-exhaustive match at test.mml, line 2, characters 11-39
      2 | let f n = match n with 0 -> 1 | 1 -> 2
                    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^
      This pattern-match is not exhaustive.
      Missing pattern: 2
    |}]

let%expect_test "bool literals" =
  show {|
let f b = match b with true -> 1
|};
  show {|
let f b = match b with true -> 1 | false -> 2 | true -> 3
|};
  [%expect
    {|
    Warning: Non-exhaustive match at test.mml, line 2, characters 11-33
      2 | let f b = match b with true -> 1
                    ^^^^^^^^^^^^^^^^^^^^^^
      This pattern-match is not exhaustive.
      Missing pattern: false
    Warning: Redundant pattern at test.mml, line 2, characters 49-53
      2 | let f b = match b with true -> 1 | false -> 2 | true -> 3
                                                          ^^^^
      This match arm is redundant.
    |}]

let%expect_test "nested constructor patterns" =
  show
    {|
type 'a list = Nil | Cons of 'a * 'a list
let f xs = match xs with Nil -> 0 | Cons (_, Nil) -> 1
|};
  [%expect
    {|
    Warning: Non-exhaustive match at test.mml, line 3, characters 12-55
      3 | let f xs = match xs with Nil -> 0 | Cons (_, Nil) -> 1
                     ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
      This pattern-match is not exhaustive.
      Missing pattern: Cons (_, Cons (_, _))
    |}]

let%expect_test "exhaustive list match" =
  show
    {|
type 'a list = Nil | Cons of 'a * 'a list
let f xs = match xs with Nil -> 0 | Cons _ -> 1
|};
  [%expect {||}]

module P = struct
  open Minml.Exhaustive

  type value = A | B of bool | C of value

  let space =
    let node = { id = 0; ctors = [] } in
    node.ctors <-
      [
        { name = "A"; arg = None };
        { name = "B"; arg = Some Bool };
        { name = "C"; arg = Some (Data node) };
      ];
    Data node

  let rec values fuel =
    let plain = [ A; B true; B false ] in
    if fuel <= 0 then plain
    else plain @ List.map (fun v -> C v) (values (fuel - 1))

  let all = values 4

  let rec matches pat value =
    match (pat, value) with
    | Wild, _ -> true
    | Con (Hctor "A", _), A -> true
    | Con (Hctor "B", [ arg ]), B bit -> matches arg (B bit)
    | Con (Hbool bit, _), B found -> bit = found
    | Con (Hctor "C", [ arg ]), C inner -> matches arg inner
    | Con _, _ -> false

  let covered pats value =
    let rec any pats =
      match pats with
      | [] -> false
      | pat :: rest -> matches pat value || any rest
    in
    any pats

  let some_value pred =
    let rec search values =
      match values with
      | [] -> false
      | value :: rest -> pred value || search rest
    in
    search all

  let every_value pred =
    let rec search values =
      match values with
      | [] -> true
      | value :: rest -> pred value && search rest
    in
    search all

  let matrix pats = List.map (fun pat -> [ pat ]) pats

  let exhaustive pats =
    match useful (matrix pats) [ space ] [ Wild ] with
    | None -> every_value (covered pats)
    | Some [ witness ] ->
        some_value (fun value ->
            matches witness value && not (covered pats value))
    | Some _ -> false

  let rec redundant seen pats =
    match pats with
    | [] -> true
    | pat :: rest ->
        let ok =
          match useful (matrix seen) [ space ] [ pat ] with
          | None ->
              every_value (fun value ->
                  if matches pat value then covered seen value else true)
          | Some [ witness ] ->
              some_value (fun value ->
                  matches witness value && matches pat value
                  && not (covered seen value))
          | Some _ -> false
        in
        ok && redundant (seen @ [ pat ]) rest

  let agrees pats = exhaustive pats && redundant [] pats

  let gen =
    let open QCheck.Gen in
    let bool_pat =
      oneof
        [
          return Wild;
          return (Con (Hbool true, []));
          return (Con (Hbool false, []));
        ]
    in
    let rec pat depth =
      if depth <= 0 then return Wild
      else
        oneof_weighted
          [
            (3, return Wild);
            (2, return (Con (Hctor "A", [])));
            (2, map (fun arg -> Con (Hctor "B", [ arg ])) bool_pat);
            (2, map (fun arg -> Con (Hctor "C", [ arg ])) (pat (depth - 1)));
          ]
    in
    list_size (int_range 0 4) (pat 2)

  let arbitrary =
    QCheck.make
      ~print:(fun pats -> String.concat " | " (List.map show_pat pats))
      gen
end

let%expect_test "usefulness agrees with enumeration" =
  QCheck.Test.check_exn
    ~rand:(Random.State.make [| 42 |])
    (QCheck.Test.make ~count:10000 ~name:"exhaustive agrees" P.arbitrary
       P.agrees);
  [%expect {||}]
