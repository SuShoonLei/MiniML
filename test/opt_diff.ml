(** Opt vs no-opt on both backends; QCheck parity. *)

open Minml

let run cfg source = Session.run_source cfg ~filename:"diff.mml" source

let same label (a : Session.answer) (b : Session.answer) =
  if a.status = b.status && a.stdout = b.stdout && a.stderr = b.stderr then
    Ok ()
  else
    Error
      (Printf.sprintf
         "%s\n\
          status %d/%d\n\
          -- a stdout --\n\
          %s-- b stdout --\n\
          %s-- a stderr --\n\
          %s-- b stderr --\n\
          %s"
         label a.status b.status a.stdout b.stdout a.stderr b.stderr)

let compare_opt backend label source =
  let base = { Session.default with backend } in
  let with_opt = { base with opt = true } in
  same (label ^ " opt") (run base source) (run with_opt source)

let report = function
  | Ok () -> ()
  | Error msg ->
      print_string msg;
      failwith "opt mismatch"

let suite =
  [
    ("arith", "1 + 2 * 3");
    ("fold-if", "if true then 4 else 5");
    ("div0", "1 / 0");
    ("let-pure", "let x = 1 in x + 2");
    ("inline", "let f = fun x -> x + 1 in f 10");
    ("rec", "let rec f n = if n = 0 then 1 else n * f (n - 1) in f 5");
    ("match", "match Cons (1, Nil) with Cons (x, _) -> x | Nil -> 0");
    ("ref", "let r = ref 0 in r := 1; !r");
    ( "record",
      {|
type point = { x : int; y : int }
let p = { x = 1; y = 2 } in p.x + p.y
|}
    );
  ]

let%expect_test "suite identical with and without --opt (interpreter)" =
  List.iter
    (fun (label, source) ->
      report (compare_opt Session.Interpreter label source))
    suite;
  print_endline "interp opt ok";
  [%expect {| interp opt ok |}]

let%expect_test "suite identical with and without --opt (vm)" =
  List.iter
    (fun (label, source) -> report (compare_opt Session.Vm label source))
    suite;
  print_endline "vm opt ok";
  [%expect {| vm opt ok |}]

let%expect_test "test/programs identical with --opt on both backends" =
  let names = [ "lists"; "sort"; "eval"; "queens" ] in
  List.iter
    (fun name ->
      let path = Filename.concat "programs" (name ^ ".mml") in
      let base_i = Session.default in
      let opt_i = { base_i with opt = true } in
      let base_v = { Session.default with backend = Session.Vm } in
      let opt_v = { base_v with opt = true } in
      report
        (same (name ^ " interp")
           (Session.run_file base_i path)
           (Session.run_file opt_i path));
      report
        (same (name ^ " vm")
           (Session.run_file base_v path)
           (Session.run_file opt_v path)))
    names;
  print_endline "programs opt ok";
  [%expect {| programs opt ok |}]

let backends_and_opt_agree (source, _) =
  match compare_opt Session.Interpreter "gen" source with
  | Error _ -> false
  | Ok () -> (
      match compare_opt Session.Vm "gen-vm" source with
      | Ok () -> true
      | Error _ -> false)

let%expect_test "QCheck: opt preserves generated terms (10000)" =
  QCheck.Test.check_exn
    ~rand:(Random.State.make [| 99 |])
    (QCheck.Test.make ~count:10000 ~name:"opt parity" Property.Terms.arbitrary
       backends_and_opt_agree);
  [%expect {||}]
