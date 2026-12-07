(** Whole programs: lists, sorting, an expression evaluator, and N-queens. *)

let run name =
  let path = Filename.concat "programs" (name ^ ".mml") in
  let answer = Minml.Session.run_file Minml.Session.default path in
  print_string answer.stdout;
  print_string answer.stderr;
  if answer.status <> 0 then Printf.printf "status %d\n" answer.status

let%expect_test "list library" =
  run "lists";
  [%expect
    {|
    3
    Cons (3, Cons (2, Cons (1, Nil)))
    Cons (1, Cons (4, Cons (9, Nil)))
    Cons (2, Cons (3, Nil))
    6
    Cons (1, Cons (2, Cons (3, Cons (4, Nil))))
  |}]

let%expect_test "insertion sort" =
  run "sort";
  [%expect {| Cons (1, Cons (2, Cons (3, Cons (4, Nil)))) |}]

let%expect_test "expression evaluator" =
  run "eval";
  [%expect {| 14 |}]

let%expect_test "four queens" =
  run "queens";
  [%expect {| 2 |}]
