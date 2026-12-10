(** Colored diagnostics (--color=always). Plain Auto output stays unchanged in
    other tests. *)

open Minml

let with_always f =
  let previous = Error.color_mode () in
  Error.set_color_mode Error.Always;
  Fun.protect ~finally:(fun () -> Error.set_color_mode previous) f

let show_error source payload sl sc el ec =
  with_always (fun () ->
      let loc : Syntax.location =
        {
          file = "test.mml";
          start_line = sl;
          start_col = sc;
          end_line = el;
          end_col = ec;
        }
      in
      print_string (Error.render ~source (Error.make payload loc)))

let show_warning source issue sl sc el ec =
  with_always (fun () ->
      let loc : Syntax.location =
        {
          file = "test.mml";
          start_line = sl;
          start_col = sc;
          end_line = el;
          end_col = ec;
        }
      in
      print_string (Error.render_warning ~source { loc; issue }))

let%expect_test "error uses red label, dim line number, red caret" =
  show_error "\n\n\n  map 5 Nil"
    (Error.Type_mismatch { actual = "int"; expected = "'a -> 'b" })
    4 6 4 7;
  [%expect
    {|
    [31mError[0m: Type mismatch at test.mml, line 4, characters 6-7
      [2m4[0m |   map 5 Nil
    [31m           ^[0m
      This expression has type int
      but an expression of type 'a -> 'b was expected
    |}]

let%expect_test "warning uses yellow label, dim line number, yellow caret" =
  show_warning "match true with true -> 1" (Error.Non_exhaustive "false") 1 1 1
    26;
  [%expect
    {|
    [33mWarning[0m: Non-exhaustive match at test.mml, line 1, characters 1-26
      [2m1[0m | match true with true -> 1
    [33m      ^^^^^^^^^^^^^^^^^^^^^^^^^[0m
      This pattern-match is not exhaustive.
      Missing pattern: false
    |}]

let%expect_test "session --color=always colors stderr" =
  let cfg = { Session.default with color = Error.Always } in
  let answer =
    Session.check_source cfg ~filename:"t.mml" "if 1 then 2 else 3"
  in
  print_string answer.stderr;
  [%expect
    {|
    [31mError[0m: Type mismatch at t.mml, line 1, characters 4-5
      [2m1[0m | if 1 then 2 else 3
    [31m         ^[0m
      This expression has type int
      but an expression of type bool was expected
    |}]

let%expect_test "never is plain even when forced path would color" =
  let previous = Error.color_mode () in
  Error.set_color_mode Error.Never;
  Fun.protect
    ~finally:(fun () -> Error.set_color_mode previous)
    (fun () ->
      let loc : Syntax.location =
        {
          file = "test.mml";
          start_line = 1;
          start_col = 1;
          end_line = 1;
          end_col = 2;
        }
      in
      print_string
        (Error.render ~source:"x"
           (Error.make
              (Error.Unbound { sort = Value; name = "x"; suggestion = None })
              loc)));
  [%expect
    {|
    Error: Unbound value at test.mml, line 1, characters 1-2
      1 | x
          ^
      Unbound value x
    |}]
