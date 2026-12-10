(** Stretch: record types, construction, field access, and functional update. *)

let show_expr source =
  match Minml.Parse.expr ~filename:"test.mml" source with
  | Ok e -> print_endline (Minml.Pretty.expr e)
  | Error err -> print_string (Minml.Error.render ~source err)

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
      | Ok (tys, _) ->
          List.iter (fun ty -> print_endline (Minml.Types.show ty)) tys)

let env source =
  match Minml.Parse.program ~filename:"test.mml" source with
  | Error err -> print_string (Minml.Error.render ~source err)
  | Ok prog -> (
      match Minml.Infer.environment prog with
      | Error err -> print_string (Minml.Error.render ~source err)
      | Ok (entries, decls) ->
          List.iter (fun d -> print_endline (Minml.Pretty.type_decl d)) decls;
          List.iter
            (fun (e : Minml.Infer.binding_view) ->
              print_endline (e.name ^ " : " ^ e.ty))
            entries)

let run source =
  match Minml.Parse.program ~filename:"test.mml" source with
  | Error err -> print_string (Minml.Error.render ~source err)
  | Ok prog -> (
      match Minml.Eval.program prog with
      | Error err -> print_string (Minml.Error.render ~source err)
      | Ok values ->
          List.iter (fun v -> print_endline (Minml.Pretty.value v)) values)

let%expect_test "record syntax forms" =
  show_program "type point = { x : int; y : int }";
  show_program "type 'a box = { value : 'a; label : int }";
  show_expr "{ x = 1; y = 2 }";
  show_expr "{ y = 2; x = 1 }";
  show_expr "p.x";
  show_expr "f p.x";
  show_expr "p.x.y";
  show_expr "{ p with x = 3 }";
  show_expr "{ p with x = 3; y = 4 }";
  [%expect
    {|
    type point = { x : int; y : int }
    type 'a box = { value : 'a; label : int }
    { x = 1; y = 2 }
    { y = 2; x = 1 }
    (p.x)
    (f (p.x))
    ((p.x).y)
    { p with x = 3 }
    { p with x = 3; y = 4 }
    |}]

let%expect_test "polymorphic record and getx" =
  env
    {|
type point = { x : int; y : int }
type 'a box = { value : 'a; label : int }
let getx p = p.x
let open_box b = b.value
|};
  check
    {|
type point = { x : int; y : int }
type 'a box = { value : 'a; label : int }
{ value = true; label = 1 }
;;
{ value = 1; label = 2 }
;;
let getx p = p.x in getx
|};
  [%expect
    {|
    type point = { x : int; y : int }
    type 'a box = { value : 'a; label : int }
    ref : 'a -> 'a ref
    getx : point -> int
    open_box : 'a box -> 'a
    bool box
    int box
    point -> int
    |}]

let%expect_test "nested access, update, function field" =
  run
    {|
type inner = { a : int }
type outer = { inn : inner }
type point = { x : int; y : int }
type 'a box = { value : 'a; label : int }
let o = { inn = { a = 7 } } in o.inn.a
;;
let p = { x = 1; y = 2 } in { p with x = 3 }
;;
let b = { value = fun x -> x + 1; label = 0 } in b.value 10
;;
let getx p = p.x in getx { y = 9; x = 4 }
|};
  [%expect
    {|
    Error: Syntax error at test.mml, line 10, characters 19-22
      10 | let b = { value = fun x -> x + 1; label = 0 } in b.value 10
                             ^^^
      Expected an expression after `=` in a field binding.
    |}]

let%expect_test "record type errors" =
  check {|
type point = { x : int; y : int }
{ x = 1 }
|};
  check {|
type point = { x : int; y : int }
{ x = 1; y = 2; x = 3 }
|};
  check {|
type point = { x : int; y : int }
{ x = 1; y = 2 }.z
|};
  check
    {|
type point = { x : int; y : int }
type 'a box = { value : 'a; label : int }
let p = { x = 1; y = 2 } in { p with label = 3 }
|};
  check {|
type point = { x : int; y : int }
type other = { x : bool }
|};
  [%expect
    {|
    Error: Missing field at test.mml, line 3, characters 1-10
      3 | { x = 1 }
          ^^^^^^^^^
      Field y is missing from this record.
    Error: Duplicate field at test.mml, line 3, characters 17-18
      3 | { x = 1; y = 2; x = 3 }
                          ^
      Field x is defined more than once.
    Error: Unbound field at test.mml, line 3, characters 18-19
      3 | { x = 1; y = 2 }.z
                           ^
      Unbound field z
      Did you mean x?
    Error: Field from another record at test.mml, line 4, characters 38-43
      4 | let p = { x = 1; y = 2 } in { p with label = 3 }
                                               ^^^^^
      Field label does not belong to record type point.
    Error: Duplicate field at test.mml, line 3, characters 16-24
      3 | type other = { x : bool }
                         ^^^^^^^^
      Field x is defined more than once.
    |}]
