(** Stretch 15: Core optimization passes. *)

open Minml

let loc =
  {
    Syntax.file = "opt.mml";
    start_line = 1;
    start_col = 1;
    end_line = 1;
    end_col = 1;
  }

let at node : Core.expr = { loc; node }

let parse_expr source =
  match Parse.expr ~filename:"opt.mml" source with
  | Ok e -> e
  | Error err -> failwith (Error.render ~source err)

let core_of source =
  let e = parse_expr source in
  let prog = Lower.program [ { loc = e.loc; value = Syntax.DExpr e } ] in
  match prog with
  | [ Core.Expr e ] -> e
  | _ -> (
      (* prelude not included — Lower.program only gets the expr decl. *)
      match
        List.find_opt (function Core.Expr _ -> true | _ -> false) prog
      with
      | Some (Core.Expr e) -> e
      | _ -> failwith "no expr")

let show e = Core.show_expr e

let%expect_test "constant folding arithmetic and if" =
  let e = Optimize.constant_fold (core_of "1 + 2 * 3") in
  print_endline (show e);
  let e = Optimize.constant_fold (core_of "if true then 1 else 2") in
  print_endline (show e);
  let e = Optimize.constant_fold (core_of "if false then 1 else 2") in
  print_endline (show e);
  [%expect {|
    7
    1
    2
    |}]

let%expect_test "constant folding must NOT fold division by zero" =
  let e = Optimize.constant_fold (core_of "1 / 0") in
  print_endline (show e);
  let e = Optimize.constant_fold (core_of "1 mod 0") in
  print_endline (show e);
  [%expect {|
    /(1, 0)
    mod(1, 0)
    |}]

let%expect_test "dead code eliminates pure unused lets" =
  let e =
    Optimize.eliminate_dead (Optimize.constant_fold (core_of "let x = 1 in 3"))
  in
  print_endline (show e);
  [%expect {| 3 |}]

let%expect_test "dead code must NOT drop impure RHS" =
  let e = Optimize.eliminate_dead (core_of "let x = print_int 1 in 3") in
  print_endline (show e);
  [%expect {| (let x/3 = (print_int/0 1) in 3) |}]

let%expect_test "inline small non-recursive function" =
  let e = Optimize.inline_small (core_of "let f = fun x -> x + 1 in f 3") in
  print_endline (show e);
  [%expect
    {| (let f/4 = (fun x/3 -> +(x/3, 1)) in (let x/5 = 3 in +(x/5, 1))) |}]

let%expect_test "inline must NOT fire on let rec" =
  let e =
    Optimize.expr
      (core_of "let rec f x = if x = 0 then 0 else f (x - 1) in f 2")
  in
  (* Still contains the recursive call to f — not fully inlined away. *)
  let text = show e in
  let has_rec =
    let n = String.length text in
    let rec find i =
      if i + 7 > n then false
      else if String.sub text i 7 = "let rec" then true
      else find (i + 1)
    in
    find 0
  in
  Printf.printf "keeps let rec: %b\n" has_rec;
  [%expect {| keeps let rec: true |}]

let%expect_test "dump-core with --opt shows folded program" =
  let cfg = { Session.default with opt = true; dump_core = true } in
  let answer = Session.run_source cfg ~filename:"opt.mml" "1 + 2" in
  let trimmed = String.trim answer.stdout in
  let result_ok = String.ends_with ~suffix:"3" trimmed in
  Printf.printf "status %d result_ok %b\n" answer.status result_ok;
  [%expect {| status 0 result_ok true |}]

let%expect_test "division by zero keeps location with --opt" =
  let cfg = { Session.default with opt = true } in
  let answer = Session.run_source cfg ~filename:"test.mml" "1 / 0" in
  print_string answer.stderr;
  [%expect
    {|
    Error: Division by zero at test.mml, line 1, characters 3-4
      1 | 1 / 0
            ^
      Division by zero.
    |}]

let%expect_test "node counts before and after optimize" =
  let sources =
    [
      "1 + 2 * 3";
      "let x = 1 in let y = 2 in x + y";
      "let f = fun x -> x + 1 in f 10";
    ]
  in
  List.iter
    (fun source ->
      let e = core_of source in
      let before = Core.count_nodes [ Core.Expr e ] in
      let after = Core.count_nodes [ Core.Expr (Optimize.expr e) ] in
      Printf.printf "%s: %d -> %d\n" source before after)
    sources;
  [%expect
    {|
    1 + 2 * 3: 5 -> 1
    let x = 1 in let y = 2 in x + y: 7 -> 7
    let f = fun x -> x + 1 in f 10: 8 -> 5
    |}]
