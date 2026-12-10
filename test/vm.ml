(** Bytecode VM: functions plus data, match, records, refs, and programs. *)

open Minml

let vm_cfg =
  { Session.default with backend = Session.Vm; dump_bytecode = false }

let run source =
  let answer = Session.run_source vm_cfg ~filename:"test.mml" source in
  if answer.stdout <> "" then print_string answer.stdout;
  if answer.stderr <> "" then print_string answer.stderr

let%expect_test "factorial" =
  run {|
let rec fact n =
  if n = 0 then 1 else n * fact (n - 1)
in
fact 5
|};
  [%expect {| 120 |}]

let%expect_test "fibonacci" =
  run
    {|
let rec fib n =
  if n <= 1 then n else fib (n - 1) + fib (n - 2)
in
fib 10
|};
  [%expect {| 55 |}]

let%expect_test "closures and currying" =
  run
    {|
let result =
  let add = fun x y -> x + y in
  let add5 = add 5 in
  add5 7
in
result
|};
  [%expect {| 12 |}]

let%expect_test "let rec captures itself" =
  run {|
let rec go n =
  if n = 0 then 0 else go (n - 1)
in
go 3
|};
  [%expect {| 0 |}]

let%expect_test "ten million tail calls" =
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

let%expect_test "division by zero keeps the location" =
  run "1 / 0";
  [%expect
    {|
    Error: Division by zero at test.mml, line 1, characters 3-4
      1 | 1 / 0
            ^
      Division by zero.
    |}]

let%expect_test "stack overflow is a clean runtime error" =
  let cfg = { vm_cfg with max_frames = 100 } in
  let source =
    {|
let rec deep n =
  if n = 0 then 0 else 1 + deep (n - 1)
in
deep 1000
|}
  in
  let answer = Session.run_source cfg ~filename:"test.mml" source in
  print_string answer.stderr;
  [%expect
    {|
    Error: Stack overflow at test.mml, line 3, characters 28-40
      3 |   if n = 0 then 0 else 1 + deep (n - 1)
                                     ^^^^^^^^^^^^
      stack overflow
    |}]

let%expect_test "dump-bytecode is non-empty" =
  let cfg = { vm_cfg with dump_bytecode = true } in
  let answer =
    Session.run_source cfg ~filename:"test.mml" "let x = 1 + 2 in x"
  in
  let has =
    let s = answer.stdout in
    let n = String.length s in
    let rec find i =
      if i + 9 > n then false
      else if String.sub s i 9 = "CONST_INT" then true
      else find (i + 1)
    in
    find 0
  in
  Printf.printf "dump %b status %d\n" has answer.status;
  [%expect {| dump true status 0 |}]

let%expect_test "tuples" =
  run "let p = (1, true, ()) in p";
  [%expect {| (1, true, ()) |}]

let%expect_test "constructors and match" =
  run {|
type 'a box = Box of 'a
let x = Box 3
match x with Box n -> n + 1
|};
  [%expect {| 4 |}]

let%expect_test "match failure keeps the location" =
  run {|
type t = A | B
match A with B -> 1
|};
  [%expect
    {|
    Warning: Non-exhaustive match at test.mml, line 3, characters 1-20
      3 | match A with B -> 1
          ^^^^^^^^^^^^^^^^^^^
      This pattern-match is not exhaustive.
      Missing pattern: A
    Error: Match failure at test.mml, line 3, characters 1-20
      3 | match A with B -> 1
          ^^^^^^^^^^^^^^^^^^^
      Match failure.
    |}]

let%expect_test "records" =
  run
    {|
type point = { x : int; y : int }
let result =
  let p = { x = 2; y = 5 } in
  let q = { p with x = 9 } in
  (p.x, q.x, q.y)
in
result
|};
  [%expect {| (2, 9, 5) |}]

let%expect_test "refs and sequences" =
  run {|
let r = ref 0 in
r := 1;
r := !r + 2;
!r
|};
  [%expect {| 3 |}]

let%expect_test "ref value prints like the interpreter" =
  run "ref 42";
  [%expect {| ref 42 |}]

let%expect_test "int switch" =
  run {|
match 2 with
| 0 -> 10
| 1 -> 11
| 2 -> 12
| _ -> 99
|};
  [%expect {| 12 |}]

let%expect_test "bool switch" =
  run {|
match false with
| true -> 1
| false -> 0
|};
  [%expect {| 0 |}]

let%expect_test "prelude map on the VM" =
  run "map (fun n -> n + 1) (Cons (1, Cons (2, Nil)))";
  [%expect {| Cons (2, Cons (3, Nil)) |}]

let%expect_test "string_get out of bounds" =
  let loc =
    {
      Syntax.file = "test.mml";
      start_line = 1;
      start_col = 1;
      end_line = 1;
      end_col = 5;
    }
  in
  let chunk =
    {
      Bytecode.code =
        [|
          Bytecode.Const_string "hi";
          Bytecode.Const_int 9;
          Bytecode.String_get;
          Bytecode.Halt;
        |];
      locs = [| loc; loc; loc; loc |];
      main_locals = 3;
    }
  in
  (match Vm.run chunk with
  | Error err -> print_string (Error.render ~source:"hi!!!" err)
  | Ok _ -> print_endline "unexpected ok");
  [%expect
    {|
    Error: Index out of bounds at test.mml, line 1, characters 1-5
      1 | hi!!!
          ^^^^
      index out of bounds
    |}]

let%expect_test "string and char values print with escapes" =
  let loc =
    {
      Syntax.file = "";
      start_line = 1;
      start_col = 1;
      end_line = 1;
      end_col = 1;
    }
  in
  let chunk =
    {
      Bytecode.code =
        [|
          Bytecode.Const_string "a\nb";
          Bytecode.Const_char '\n';
          Bytecode.Make_tuple 2;
          Bytecode.Halt;
        |];
      locs = [| loc; loc; loc; loc |];
      main_locals = 3;
    }
  in
  (match Vm.run chunk with
  | Ok [ v ] -> print_endline (Vm.show_value v)
  | Ok _ -> print_endline "bad arity"
  | Error _ -> print_endline "error");
  [%expect {| ("a\nb", '\n') |}]

let compare_program name =
  let path = Filename.concat "programs" (name ^ ".mml") in
  let interp = Session.run_file Session.default path in
  let vm = Session.run_file vm_cfg path in
  if interp.stdout = vm.stdout && interp.stderr = vm.stderr then
    Printf.printf "%s match\n" name
  else (
    Printf.printf "%s MISMATCH\n" name;
    Printf.printf "interp stdout:\n%s\nvm stdout:\n%s" interp.stdout vm.stdout)

let%expect_test "programs vs interpreter" =
  compare_program "lists";
  compare_program "sort";
  compare_program "eval";
  compare_program "queens";
  [%expect
    {|
    lists match
    sort match
    eval match
    queens match
    |}]
