(** Stretch 14c: interpreter vs VM — suite programs, QCheck parity, and fuzz. *)

open Minml

let interp_cfg = Session.default
let vm_cfg = { Session.default with backend = Session.Vm }

let same_answer label (a : Session.answer) (b : Session.answer) =
  if a.status = b.status && a.stdout = b.stdout && a.stderr = b.stderr then
    Ok ()
  else
    Error
      (Printf.sprintf
         "%s MISMATCH\n\
          status %d vs %d\n\
          --- interp stdout ---\n\
          %s--- vm stdout ---\n\
          %s--- interp stderr ---\n\
          %s--- vm stderr ---\n\
          %s"
         label a.status b.status a.stdout b.stdout a.stderr b.stderr)

let compare_source label source =
  let a = Session.run_source interp_cfg ~filename:"diff.mml" source in
  let b = Session.run_source vm_cfg ~filename:"diff.mml" source in
  same_answer label a b

let compare_file path =
  let a = Session.run_file interp_cfg path in
  let b = Session.run_file vm_cfg path in
  same_answer path a b

(** Executable MiniML programs drawn from the expect-test suite (Session +
    prelude). Sources that only type-check or only pretty-print are omitted. *)
let suite_programs =
  [
    ( "eval/factorial",
      {|
let rec fact n = if n = 0 then 1 else n * fact (n - 1) in
fact 10
|} );
    ( "eval/fib",
      {|
let rec fib n = if n <= 1 then n else fib (n - 1) + fib (n - 2) in
fib 10
|}
    );
    ("eval/closures", {|
let x = 1 in
let f y = x + y in
let x = 40 in
f 2
|});
    ("eval/curry", {|
let add x y = x + y in
let add3 = add 3 in
add3 4
|});
    ( "eval/mutual",
      {|
let rec even n = if n = 0 then true else odd (n - 1)
    and odd n = if n = 0 then false else even (n - 1) in
even 6
|}
    );
    ("eval/fun", {| fun x -> x |});
    ( "eval/list-length",
      {|
let rec length xs =
  match xs with
  | Nil -> 0
  | Cons (_, rest) -> 1 + length rest
in
length (Cons (1, Cons (2, Nil)))
|}
    );
    ( "eval/tail-loop-small",
      {|
let rec loop n =
  if n = 0 then 0
  else
    let m = n - 1 in
    loop m
in
loop 1000
|}
    );
    ("eval/div0", "1 / 0");
    ("eval/match-fail", "match false with true -> 1");
    ("eval/tuple", "(1, true, ())");
    ("data/match-tuple", "match (1, true) with (n, b) -> if b then n else 0");
    ("data/cons-inst", {|
(Cons (1, Nil), Cons (true, Nil))
|});
    ("data/match-cons", {|
match Cons (1, Nil) with Cons (x, _) -> x
|});
    ("data/lit-match", "match 1 with 1 -> true | _ -> false");
    ( "refs/counter",
      {|
let counter =
  let c = ref 0 in
  fun u -> (c := !c + 1; !c)
in
(counter (), counter (), counter ())
|}
    );
    ("refs/seq", "let r = ref 0 in r := 1; r := !r + 2; !r");
    ("refs/print-ref", "ref 42");
    ( "records/access-update",
      {|
type point = { x : int; y : int }
let result =
  let p = { x = 1; y = 2 } in
  let q = { p with x = 3 } in
  (p.x, q.x, q.y)
in
result
|}
    );
    ( "records/nested",
      {|
type inner = { a : int }
type outer = { inn : inner }
let o = { inn = { a = 7 } } in o.inn.a
|}
    );
    ("vm/int-switch", {|
match 2 with
| 0 -> 10
| 1 -> 11
| 2 -> 12
| _ -> 99
|});
    ("vm/bool-switch", {|
match false with
| true -> 1
| false -> 0
|});
    ("vm/prelude-map", "map (fun n -> n + 1) (Cons (1, Cons (2, Nil)))");
    ("polish/id", "let id = fun x -> x in (id 1, id true)");
  ]

let report = function
  | Ok () -> ()
  | Error msg ->
      print_string msg;
      failwith "differential mismatch"

let%expect_test "suite programs match on both backends" =
  List.iter
    (fun (label, source) -> report (compare_source label source))
    suite_programs;
  print_endline "suite ok";
  [%expect {| suite ok |}]

let%expect_test "test/programs match on both backends" =
  let names = [ "lists"; "sort"; "eval"; "queens" ] in
  List.iter
    (fun name ->
      let path = Filename.concat "programs" (name ^ ".mml") in
      report (compare_file path))
    names;
  print_endline "programs ok";
  [%expect {| programs ok |}]

let backends_agree (source, _) =
  match compare_source "gen" source with Ok () -> true | Error _ -> false

let%expect_test "generated well-typed terms agree (10000)" =
  QCheck.Test.check_exn
    ~rand:(Random.State.make [| 42 |])
    (QCheck.Test.make ~count:10000 ~name:"backend parity"
       Property.Terms.arbitrary backends_agree);
  [%expect {||}]

let exercise_backend cfg source =
  ignore (Session.run_source cfg ~filename:"fuzz.mml" source)

let no_crash_both source =
  try
    exercise_backend interp_cfg source;
    exercise_backend vm_cfg source;
    true
  with _ -> false

let%expect_test "fuzz both backends: random source" =
  QCheck.Test.check_exn
    ~rand:(Random.State.make [| 7 |])
    (QCheck.Test.make ~count:10000 ~name:"fuzz both random"
       (QCheck.make ~print:String.escaped Property.random_source)
       no_crash_both);
  [%expect {||}]

let%expect_test "fuzz both backends: mutated source" =
  QCheck.Test.check_exn
    ~rand:(Random.State.make [| 11 |])
    (QCheck.Test.make ~count:10000 ~name:"fuzz both mutate"
       (QCheck.make ~print:String.escaped Property.mutated)
       no_crash_both);
  [%expect {||}]
