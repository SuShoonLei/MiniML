(** Stretch: mutable references and the value restriction. *)

let env source =
  match Minml.Parse.program ~filename:"test.mml" source with
  | Error err -> print_string (Minml.Error.render ~source err)
  | Ok prog -> (
      match
        Minml.Parse.program ~filename:"prelude.mml" Minml.Prelude.source
      with
      | Error err ->
          print_string (Minml.Error.render ~source:Minml.Prelude.source err)
      | Ok prelude -> (
          match Minml.Infer.environment ~builtins:true (prelude @ prog) with
          | Error err -> print_string (Minml.Error.render ~source err)
          | Ok (entries, _) ->
              List.iter
                (fun (e : Minml.Infer.binding_view) ->
                  if e.name = "r" || e.name = "id" || e.name = "counter" then
                    print_endline (e.name ^ " : " ^ e.ty))
                entries))

let check source =
  match Minml.Parse.program ~filename:"test.mml" source with
  | Error err -> print_string (Minml.Error.render ~source err)
  | Ok prog -> (
      match
        Minml.Parse.program ~filename:"prelude.mml" Minml.Prelude.source
      with
      | Error err ->
          print_string (Minml.Error.render ~source:Minml.Prelude.source err)
      | Ok prelude -> (
          match Minml.Infer.program ~builtins:true (prelude @ prog) with
          | Error err -> print_string (Minml.Error.render ~source err)
          | Ok (tys, warnings) ->
              List.iter
                (fun w -> print_string (Minml.Error.render_warning ~source w))
                warnings;
              List.iter (fun ty -> print_endline (Minml.Types.show ty)) tys))

let run source =
  match Minml.Parse.program ~filename:"test.mml" source with
  | Error err -> print_string (Minml.Error.render ~source err)
  | Ok prog -> (
      match
        Minml.Parse.program ~filename:"prelude.mml" Minml.Prelude.source
      with
      | Error err ->
          print_string (Minml.Error.render ~source:Minml.Prelude.source err)
      | Ok prelude -> (
          match Minml.Infer.program ~builtins:true (prelude @ prog) with
          | Error err -> print_string (Minml.Error.render ~source err)
          | Ok (_, warnings) -> (
              List.iter
                (fun w -> print_string (Minml.Error.render_warning ~source w))
                warnings;
              match Minml.Eval.exec Minml.Eval.initial (prelude @ prog) with
              | Error err -> print_string (Minml.Error.render ~source err)
              | Ok (_, values) ->
                  List.iter
                    (fun v -> print_endline (Minml.Pretty.value v))
                    values)))

let show_expr source =
  match Minml.Parse.expr ~filename:"test.mml" source with
  | Ok e -> print_endline (Minml.Pretty.expr e)
  | Error err -> print_string (Minml.Error.render ~source err)

let%expect_test "ref syntax forms" =
  show_expr "ref 1";
  show_expr "!r";
  show_expr "f !r";
  show_expr "r := 1";
  show_expr "a; b; c";
  show_expr "match x with A -> a; b | B -> c";
  show_expr "{ x = 1; y = 2 }";
  [%expect
    {|
    (ref 1)
    (!r)
    (f (!r))
    (r := 1)
    (a; (b; c))
    (match x with | A -> (a; b) | B -> c)
    { x = 1; y = 2 }
    |}]

let%expect_test "value restriction soundness" =
  check
    {|
let r = ref Nil in (r := Cons (1, Nil); match !r with Nil -> true | Cons (b, _) -> b)
|};
  [%expect
    {|
    Error: Type mismatch at test.mml, line 2, characters 84-85
      2 | let r = ref Nil in (r := Cons (1, Nil); match !r with Nil -> true | Cons (b, _) -> b)
                                                                                             ^
      This expression has type int
      but an expression of type bool was expected
    |}]

let%expect_test "weak variables and still-polymorphic fun" =
  env {| let r = ref Nil |};
  env {| let id = fun x -> x |};
  check {| let id = fun x -> x in (id 1, id true) |};
  [%expect {|
    r : '_a list ref
    id : 'a -> 'a
    int * bool
    |}]

let%expect_test "counter closure over a ref" =
  run
    {|
let counter =
  let c = ref 0 in
  fun u -> (c := !c + 1; !c)
in
(counter (), counter (), counter ())
|};
  [%expect {| (1, 2, 3) |}]

let%expect_test "non-unit sequence warns" =
  check {|1; 2|};
  [%expect
    {|
    Warning: Non-unit sequence at test.mml, line 1, characters 1-2
      1 | 1; 2
          ^
      This expression should have type unit.
      Its value is discarded by the sequence.
    int
    |}]

let%expect_test "ref cannot be redefined" =
  check {|type 'a ref = Nil|};
  [%expect
    {|
    Error: Reserved type name at test.mml, line 1, characters 9-12
      1 | type 'a ref = Nil
                  ^^^
      The type constructor ref is built-in and cannot be redefined.
    |}]
