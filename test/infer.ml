let check source =
  match Minml.Parse.expr ~filename:"test.mml" source with
  | Error err -> print_string (Minml.Error.render ~source err)
  | Ok expr -> (
      match Minml.Infer.expr expr with
      | Error err -> print_string (Minml.Error.render ~source err)
      | Ok (ty, _) -> print_endline (Minml.Types.show ty))

let check_program source =
  match Minml.Parse.program ~filename:"test.mml" source with
  | Error err -> print_string (Minml.Error.render ~source err)
  | Ok prog -> (
      match Minml.Infer.program prog with
      | Error err -> print_string (Minml.Error.render ~source err)
      | Ok (tys, _) ->
          List.iter (fun ty -> print_endline (Minml.Types.show ty)) tys)

let%expect_test "identity" =
  check "fun x -> x";
  [%expect {| 'a -> 'a |}]

let%expect_test "occurs check" =
  check "fun x -> x x";
  [%expect
    {|
    Error: Infinite type at test.mml, line 1, characters 12-13
      1 | fun x -> x x
                     ^
      This expression has an infinite type.
    |}]

let%expect_test "if condition must be bool" =
  check "if 1 then 2 else 3";
  [%expect
    {|
    Error: Type mismatch at test.mml, line 1, characters 4-5
      1 | if 1 then 2 else 3
             ^
      This expression has type int
      but an expression of type bool was expected
    |}]

let%expect_test "let generalizes id" =
  check "let id = fun x -> x in (id 1, id true)";
  check "let id = fun x -> x in if id true then id 1 else 2";
  [%expect {|
    int * bool
    int
    |}]

let%expect_test "a lambda-bound variable is not generalized" =
  check "fun x -> (x 1, x true)";
  check "fun x -> let y = x in (y 1, y true)";
  check "fun x -> let f = fun y -> if true then y else x in (f 1, f true)";
  [%expect
    {|
    Error: Type mismatch at test.mml, line 1, characters 18-22
      1 | fun x -> (x 1, x true)
                           ^^^^
      This expression has type bool
      but an expression of type int was expected
    Error: Type mismatch at test.mml, line 1, characters 31-35
      1 | fun x -> let y = x in (y 1, y true)
                                        ^^^^
      This expression has type bool
      but an expression of type int was expected
    Error: Type mismatch at test.mml, line 1, characters 60-64
      1 | fun x -> let f = fun y -> if true then y else x in (f 1, f true)
                                                                     ^^^^
      This expression has type bool
      but an expression of type int was expected
    |}]

let%expect_test "nested lets" =
  check "fun x -> let y = x in y";
  check "let id = fun x -> x in let f = fun y -> id y in (f 1, f true)";
  check "let f = fun x -> let y = x in y in (f 1, f true)";
  check "let f = fun x -> let g = fun y -> x in (g 1, g true, x) in f";
  check "fun x -> let f = fun y -> if true then y else x in f";
  check "let k = fun x -> let id = fun y -> y in id x in (k 1, k true)";
  [%expect
    {|
    'a -> 'a
    int * bool
    int * bool
    'a -> 'a * 'a * 'a
    'a -> 'a -> 'a
    int * bool
    |}]

let%expect_test "polymorphic map" =
  check_program
    {|
type 'a list = Nil | Cons of 'a * 'a list
let rec map f xs =
  match xs with
  | Nil -> Nil
  | Cons (x, r) -> Cons (f x, map f r)
in
(map (fun x -> x + 1) (Cons (1, Nil)), map (fun b -> b) (Cons (true, Nil)))
|};
  [%expect {| int list * bool list |}]

let%expect_test "top-level let is polymorphic" =
  check_program {|
let id = fun x -> x;;
id 1;;
id true
|};
  [%expect {|
    int
    bool
    |}]

let%expect_test "let rec and" =
  check
    {|
let rec even n = if n = 0 then true else odd (n - 1)
    and odd n = if n = 0 then false else even (n - 1) in
even
|};
  [%expect {| int -> bool |}]

let%expect_test "arithmetic and equality" =
  check "fun x -> x + 1";
  check "fun x -> x = x";
  [%expect {|
    int -> int
    'a -> bool
    |}]

let%expect_test "unbound value suggests a close name" =
  check "let map = fun x -> x in ma";
  [%expect
    {|
    Error: Unbound value at test.mml, line 1, characters 25-27
      1 | let map = fun x -> x in ma
                                  ^^
      Unbound value ma
      Did you mean map?
    |}]

let%expect_test "multiple parameters" =
  check "fun x y -> x";
  [%expect {| 'a -> 'b -> 'a |}]

let%expect_test "application of a non-function" =
  check "1 2";
  [%expect
    {|
    Error: Type mismatch at test.mml, line 1, characters 1-2
      1 | 1 2
          ^
      This expression has type int
      but an expression of type 'a -> 'b was expected
    |}]

let%expect_test "map" =
  check_program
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

let render mode source =
  match Minml.Parse.expr ~filename:"test.mml" source with
  | Error err -> Minml.Error.render ~source err
  | Ok expr -> (
      match Minml.Infer.expr ~mode expr with
      | Error err -> Minml.Error.render ~source err
      | Ok (ty, _) -> Minml.Types.show ty ^ "\n")

let render_program mode source =
  match Minml.Parse.program ~filename:"test.mml" source with
  | Error err -> Minml.Error.render ~source err
  | Ok prog -> (
      match Minml.Infer.program ~mode prog with
      | Error err -> Minml.Error.render ~source err
      | Ok (tys, _) ->
          String.concat "" (List.map (fun ty -> Minml.Types.show ty ^ "\n") tys)
      )

let agree label render sources =
  List.iter
    (fun source ->
      let oracle = render Minml.Infer.Oracle source in
      let levels = render Minml.Infer.Levels source in
      if oracle <> levels then
        Printf.printf "DIFF %s\n%s\n--- oracle ---\n%s--- levels ---\n%s" label
          source oracle levels)
    sources

let%expect_test "oracle and levels agree" =
  agree "expr" render
    [
      "fun x -> x";
      "let id = fun x -> x in (id 1, id true)";
      "let id = fun x -> x in if id true then id 1 else 2";
      "fun x -> (x 1, x true)";
      "fun x -> let y = x in (y 1, y true)";
      "fun x -> let y = x in let z = y in (z 1, z true)";
      "fun x -> let y = x in y";
      "let id = fun x -> x in let f = fun y -> id y in (f 1, f true)";
      "let id = fun x -> x in let f = fun y -> id y in let g = fun z -> f z in \
       (g 1, g true)";
      "let f = fun x -> let y = x in y in (f 1, f true)";
      "let f = fun x -> let g = fun y -> x in (g 1, g true, x) in f";
      "let f = fun x -> let g = fun y -> (x, y) in g in (f 1 true, f true 1)";
      "fun x -> let f = fun y -> if true then y else x in f";
      "fun x -> let f = fun y -> if true then y else x in (f 1, f true)";
      "let k = fun x -> let id = fun y -> y in id x in (k 1, k true)";
      "let id = fun x -> x and const = fun x -> fun y -> x in (id true, const \
       1 false)";
      "fun x -> x + 1";
      "fun x -> x = x";
      "fun x -> x x";
      "if 1 then 2 else 3";
      "1 2";
      "let rec id x = x in (id 1, id true)";
      {|let rec even n = if n = 0 then true else odd (n - 1)
    and odd n = if n = 0 then false else even (n - 1) in
even|};
      "let rec f x = f x in f";
    ];
  agree "program" render_program
    [
      {|
let id = fun x -> x;;
id 1;;
id true
|};
      {|
type 'a list = Nil | Cons of 'a * 'a list
let rec map f xs =
  match xs with
  | Nil -> Nil
  | Cons (x, r) -> Cons (f x, map f r)
in
(map (fun x -> x + 1) (Cons (1, Nil)), map (fun b -> b) (Cons (true, Nil)))
|};
    ];
  [%expect {||}]

let%expect_test "fresh variables copy the generator level" =
  let gen = Minml.Types.create () in
  let first = Minml.Types.fresh gen in
  Minml.Types.set_level gen 3;
  let second = Minml.Types.fresh gen in
  let level = function Minml.Types.Var v -> v.level | _ -> -1 in
  Printf.printf "%d %d\n" (level first) (level second);
  [%expect {| 0 3 |}]

let%expect_test "unifying a variable with a type identifies them" =
  let gen = Minml.Types.create () in
  let var = Minml.Types.fresh gen in
  let arrow = Minml.Types.Arrow (Minml.Types.fresh gen, Minml.Types.Int) in
  match Minml.Unify.unify var arrow with
  | Error _ -> print_endline "failed"
  | Ok () ->
      let left, right = Minml.Types.show_pair var arrow in
      Printf.printf "%s\n%s\n%s\n" left right
        (if Minml.Types.equal var arrow then "equal" else "not equal");
      print_endline
        (if Minml.Types.equal var Minml.Types.Int then "same" else "different");
      [%expect {|
    'a -> int
    'a -> int
    equal
    different
    |}]

let copy (left, right) =
  let open Minml.Types in
  let gen = create () in
  let table = Hashtbl.create 16 in
  let rec go ty =
    match repr ty with
    | Var v -> (
        match Hashtbl.find_opt table v.id with
        | Some copied -> copied
        | None ->
            let saved = level gen in
            set_level gen v.level;
            let copied = fresh gen in
            set_level gen saved;
            Hashtbl.add table v.id copied;
            copied)
    | Int -> Int
    | Bool -> Bool
    | Unit -> Unit
    | Arrow (dom, cod) -> Arrow (go dom, go cod)
    | Tuple tys -> Tuple (List.map go tys)
    | Constr (args, name) -> Constr (List.map go args, name)
  in
  (go left, go right)

let succeeds = function Ok () -> true | Error _ -> false

let pair_gen =
  let open QCheck.Gen in
  int_range 1 4 >>= fun nvars ->
  let gen = Minml.Types.create () in
  let vars = List.init nvars (fun _ -> Minml.Types.fresh gen) in
  let leaf =
    oneof_weighted
      [
        (3, oneof_list vars);
        (1, return Minml.Types.Int);
        (1, return Minml.Types.Bool);
        (1, return Minml.Types.Unit);
      ]
  in
  let rec typ depth =
    if depth = 0 then leaf
    else
      oneof_weighted
        [
          (4, leaf);
          ( 2,
            map2
              (fun a b -> Minml.Types.Arrow (a, b))
              (typ (depth - 1))
              (typ (depth - 1)) );
          ( 1,
            map
              (fun tys -> Minml.Types.Tuple tys)
              (list_size (int_range 2 3) (typ (depth - 1))) );
          ( 1,
            map2
              (fun tys name -> Minml.Types.Constr (tys, name))
              (list_size (int_range 0 2) (typ (depth - 1)))
              (oneof_list [ "t"; "u" ]) );
        ]
  in
  pair (typ 3) (typ 3)

let arbitrary =
  QCheck.make
    ~print:(fun (left, right) ->
      let left, right = Minml.Types.show_pair left right in
      left ^ " ~ " ^ right)
    pair_gen

let%expect_test "unify succeeds only when the two sides match" =
  QCheck.Test.check_exn
    ~rand:(Random.State.make [| 42 |])
    (QCheck.Test.make ~count:10000 ~name:"unify equal" arbitrary (fun pair ->
         let left, right = copy pair in
         match Minml.Unify.unify left right with
         | Ok () -> Minml.Types.equal left right
         | Error _ -> true));
  [%expect {||}]

let%expect_test "unify is symmetric" =
  QCheck.Test.check_exn
    ~rand:(Random.State.make [| 42 |])
    (QCheck.Test.make ~count:10000 ~name:"unify symmetric" arbitrary
       (fun pair ->
         let left1, right1 = copy pair in
         let left2, right2 = copy pair in
         succeeds (Minml.Unify.unify left1 right1)
         = succeeds (Minml.Unify.unify right2 left2)));
  [%expect {||}]
