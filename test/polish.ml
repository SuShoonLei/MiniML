(** Diagnostics, the prelude, and the command line. *)

let cfg = Minml.Session.default
let strict = { cfg with Minml.Session.strict = true }

let dumped =
  { cfg with Minml.Session.dump_ast = true; Minml.Session.dump_types = true }

let show (answer : Minml.Session.answer) =
  Printf.printf "status %d\n" answer.status;
  if answer.stdout <> "" then Printf.printf "stdout:\n%s" answer.stdout;
  if answer.stderr <> "" then Printf.printf "stderr:\n%s" answer.stderr

let check source =
  show (Minml.Session.check_source cfg ~filename:"test.mml" source)

let run source = show (Minml.Session.run_source cfg ~filename:"test.mml" source)

let%expect_test "prelude type-checks with no warnings" =
  match Minml.Parse.program ~filename:"prelude.mml" Minml.Prelude.source with
  | Error err ->
      print_string (Minml.Error.render ~source:Minml.Prelude.source err)
  | Ok prog ->
      (match Minml.Infer.program ~builtins:true prog with
      | Error err ->
          print_string (Minml.Error.render ~source:Minml.Prelude.source err)
      | Ok (_, []) -> (
          match Minml.Infer.environment ~builtins:true prog with
          | Error err ->
              print_string (Minml.Error.render ~source:Minml.Prelude.source err)
          | Ok (entries, decls) ->
              List.iter
                (fun decl -> print_endline (Minml.Pretty.type_decl decl))
                decls;
              List.iter
                (fun (entry : Minml.Infer.binding_view) ->
                  print_endline (entry.name ^ " : " ^ entry.ty))
                entries)
      | Ok (_, warnings) ->
          List.iter
            (fun warning ->
              print_string
                (Minml.Error.render_warning ~source:Minml.Prelude.source warning))
            warnings);
      [%expect
        {|
        type 'a list = Nil | Cons of 'a * 'a list
        type 'a option = None | Some of 'a
        ref : 'a -> 'a ref
        print_int : int -> unit
        print_bool : bool -> unit
        map : ('a -> 'b) -> 'a list -> 'b list
        filter : ('a -> bool) -> 'a list -> 'a list
        fold_left : ('a -> 'b -> 'a) -> 'a -> 'b list -> 'a
        fold_right : ('a -> 'b -> 'b) -> 'a list -> 'b -> 'b
        length : 'a list -> int
        append : 'a list -> 'a list -> 'a list
        rev : 'a list -> 'a list
        fst : 'a * 'b -> 'a
        snd : 'a * 'b -> 'b
        not : bool -> bool
        |}]

let%expect_test "type mismatch names both types" =
  check "map 5 Nil";
  [%expect
    {|
    status 1
    stderr:
    Error: Type mismatch at test.mml, line 1, characters 5-6
      1 | map 5 Nil
              ^
      This expression has type int
      but an expression of type 'a -> 'b was expected
    |}]

let%expect_test "close names get a suggestion" =
  check "lenght";
  check "type t = Leaf | Node\nLeef";
  check "zzzz";
  [%expect
    {|
    status 1
    stderr:
    Error: Unbound value at test.mml, line 1, characters 1-7
      1 | lenght
          ^^^^^^
      Unbound value lenght
      Did you mean length?
    status 1
    stderr:
    Error: Unbound constructor at test.mml, line 2, characters 1-5
      2 | Leef
          ^^^^
      Unbound constructor Leef
      Did you mean Leaf?
    status 1
    stderr:
    Error: Unbound value at test.mml, line 1, characters 1-5
      1 | zzzz
          ^^^^
      Unbound value zzzz
    |}]

let%expect_test "a missing pattern is a warning until --strict" =
  let source = "match true with true -> 1" in
  show (Minml.Session.check_source cfg ~filename:"test.mml" source);
  show (Minml.Session.check_source strict ~filename:"test.mml" source);
  show (Minml.Session.run_source strict ~filename:"test.mml" source);
  [%expect
    {|
    status 0
    stderr:
    Warning: Non-exhaustive match at test.mml, line 1, characters 1-26
      1 | match true with true -> 1
          ^^^^^^^^^^^^^^^^^^^^^^^^^
      This pattern-match is not exhaustive.
      Missing pattern: false
    status 1
    stderr:
    Error: Non-exhaustive match at test.mml, line 1, characters 1-26
      1 | match true with true -> 1
          ^^^^^^^^^^^^^^^^^^^^^^^^^
      This pattern-match is not exhaustive.
      Missing pattern: false
    status 1
    stderr:
    Error: Non-exhaustive match at test.mml, line 1, characters 1-26
      1 | match true with true -> 1
          ^^^^^^^^^^^^^^^^^^^^^^^^^
      This pattern-match is not exhaustive.
      Missing pattern: false
    |}]

let%expect_test "a redundant arm stays a warning" =
  let source = "match true with true -> 1 | false -> 2 | true -> 3" in
  show (Minml.Session.run_source strict ~filename:"test.mml" source);
  [%expect
    {|
    status 0
    stdout:
    1
    stderr:
    Warning: Redundant pattern at test.mml, line 1, characters 42-46
      1 | match true with true -> 1 | false -> 2 | true -> 3
                                                   ^^^^
      This match arm is redundant.
    |}]

let%expect_test "builtins and prelude functions" =
  run "print_int 42";
  run "print_bool false";
  show (Minml.Session.check_source cfg ~filename:"test.mml" "print_int 42");
  run
    {|let xs = Cons (1, Cons (2, Nil));;
fold_left (fun acc n -> acc + n) 0 xs;;
fold_right (fun n acc -> Cons (n, acc)) xs Nil;;
filter (fun n -> n <> 1) xs;;
snd (1, true);;
fst (true, 1)
|};
  [%expect
    {|
    status 0
    stdout:
    42()
    status 0
    stdout:
    false()
    status 0
    status 0
    stdout:
    3
    Cons (1, Cons (2, Nil))
    Cons (2, Nil)
    true
    true
    |}]

let%expect_test "dump the ast and the types" =
  show (Minml.Session.run_source dumped ~filename:"test.mml" "fun x -> x");
  [%expect
    {|
    status 0
    stdout:
    (fun x -> x)
    'a -> 'a
    <fun>
    |}]

let%expect_test "the repl keeps definitions" =
  match Minml.Session.boot () with
  | Error err ->
      print_string (Minml.Error.render ~source:Minml.Prelude.source err)
  | Ok state ->
      let state, defined = Minml.Session.phrase cfg state "let x = 1;;" in
      let state, bad = Minml.Session.phrase cfg state "let y = 1 + true;;" in
      let state, value = Minml.Session.phrase cfg state "x;;" in
      let _state, typed = Minml.Session.phrase cfg state ":type x + 2" in
      show defined;
      show bad;
      show value;
      show typed;
      [%expect
        {|
    status 0
    status 1
    stderr:
    Error: Type mismatch at repl-2, line 1, characters 13-17
      1 | let y = 1 + true;;
                      ^^^^
      This expression has type bool
      but an expression of type int was expected
    status 0
    stdout:
    1
    status 0
    stdout:
    int
    |}]

let%expect_test "repl commands and multi-line input" =
  let open Minml.Session in
  let yes = function true -> "yes" | false -> "no" in
  print_endline (yes (ready "let x = 1"));
  print_endline (yes (ready "let x = 1;;"));
  print_endline (yes (ready "(* ;; *)\nlet x = 1"));
  print_endline (yes (ready "(* (* ;; *) *) ;;"));
  print_endline (yes (immediate ":quit"));
  print_endline (yes (immediate ":load a.mml"));
  print_endline (yes (immediate ":type 1 + 2"));
  print_endline (yes (immediate ":type 1 +"));
  print_endline (yes (immediate "1 + 2;;"));
  (match parse_args [ "check"; "--dump-types"; "--strict"; "a.mml" ] with
  | Ok (Check (cfg, "a.mml")) when cfg.strict && cfg.dump_types ->
      print_endline "check"
  | _ -> print_endline "bad check");
  (match parse_args [ "repl" ] with
  | Ok (Repl _) -> print_endline "repl"
  | _ -> print_endline "bad repl");
  (match parse_args [ "run" ] with
  | Error _ -> print_endline "usage"
  | Ok _ -> print_endline "bad usage");
  [%expect
    {|
    no
    yes
    no
    yes
    yes
    yes
    yes
    no
    no
    check
    repl
    usage
    |}]
