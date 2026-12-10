(** Extra cases so the less-traveled branches of evaluation, parsing, and the
    session still run. *)

let kind (err : Minml.Error.t) =
  match err.payload with
  | Minml.Error.Division_by_zero -> "div0"
  | Minml.Error.Match_failure -> "match"
  | Minml.Error.Stack_overflow -> "stackoverflow"
  | Minml.Error.Index_out_of_bounds -> "oob"
  | Minml.Error.Applied_non_function -> "apply"
  | Minml.Error.Bad_constructor_arity -> "arity"
  | Minml.Error.Bad_primitive -> "prim"
  | Minml.Error.Recursive_value -> "rec"
  | Minml.Error.Duplicate_constructor _ -> "dup-ctor"
  | Minml.Error.Duplicate_binding _ -> "dup-bind"
  | Minml.Error.Unbound _ -> "unbound"
  | Minml.Error.Unexpected_token tok -> "token " ^ tok
  | Minml.Error.Unexpected_end -> "end"
  | Minml.Error.Syntax_message msg ->
      let n = String.length msg in
      let msg =
        if n > 0 && msg.[n - 1] = '\n' then String.sub msg 0 (n - 1) else msg
      in
      "syntax " ^ msg
  | Minml.Error.Invalid_character _ -> "char"
  | Minml.Error.Invalid_integer _ -> "integer"
  | Minml.Error.Unterminated_comment -> "comment"
  | Minml.Error.Nesting_too_deep -> "deep"
  | Minml.Error.Unexpected_failure _ -> "unexpected"
  | _ -> "other"

let eval_one source =
  match Minml.Parse.program ~filename:"c.mml" source with
  | Error err -> kind err
  | Ok prog -> (
      match Minml.Eval.program prog with
      | Error err -> kind err
      | Ok vs -> String.concat "," (List.map Minml.Pretty.value vs))

let exec_initial source =
  Minml.Eval.with_output ignore (fun () ->
      match Minml.Parse.program ~filename:"c.mml" source with
      | Error err -> kind err
      | Ok prog -> (
          match Minml.Eval.exec Minml.Eval.initial prog with
          | Error err -> kind err
          | Ok (_, vs) -> String.concat "," (List.map Minml.Pretty.value vs)))

let line name result = Printf.printf "%s %s\n" name result

let%expect_test "runtime and ill-typed evaluation" =
  line "mod0" (eval_one "1 mod 0");
  line "mod2" (eval_one "1 mod 2");
  line "div" (eval_one "4 / 2");
  line "ne" (eval_one "1 <> 2");
  line "le" (eval_one "1 <= 1");
  line "ge" (eval_one "2 >= 1");
  line "left" (eval_one "1 / 0 + 1");
  line "right" (eval_one "1 + 1 / 0");
  line "tuple-l" (eval_one "(1 / 0, 2)");
  line "tuple-r" (eval_one "(1, 1 / 0)");
  line "neg" (eval_one "-(1 / 0)");
  line "if" (eval_one "if 1 / 0 then 1 else 2");
  line "let" (eval_one "let x = 1 / 0 in x");
  line "and-r" (eval_one "let x = 1 and y = 1 / 0 in y");
  line "and-l" (eval_one "let x = 1 / 0 and y = 1 in y");
  line "app" (eval_one "(fun x -> x) (1 / 0)");
  line "match" (eval_one "match 1 / 0 with _ -> 1");
  line "and-op" (eval_one "true && (1 / 0 = 0)");
  line "or-op" (eval_one "false || (1 / 0 = 0)");
  line "rec-div" (eval_one "let rec f n = 1 / 0 in f 1");
  line "min-div" (eval_one "let m = -4611686018427387903 - 1 in m / -1");
  line "min-mod" (eval_one "let m = -4611686018427387903 - 1 in m mod -1");
  line "eq-mix" (eval_one "1 = true");
  line "lt-mix" (eval_one "1 < true");
  line "add-mix" (eval_one "1 + true");
  line "if-int" (eval_one "if 1 then 2 else 3");
  line "neg-bool" (eval_one "-true");
  line "and-int" (eval_one "1 && 2");
  line "or-int" (eval_one "1 || 2");
  line "eq-len" (eval_one "(1, 2) = (1, 2, 3)");
  line "eq-fun" (eval_one "(fun x -> x) = (fun y -> y)");
  line "apply" (eval_one "1 2");
  line "ctor-few" (eval_one "type t = A of int\nA");
  line "ctor-many" (eval_one "type t = A\nA 1");
  line "ctor-tuple" (eval_one "type t = A of int * int\nA 1");
  line "pat-arity" (eval_one "type t = A of int\nmatch A 1 with A -> 0");
  line "dup-ctor" (eval_one "type t = A | A\n()");
  line "dup-bind" (eval_one "match (1, 2) with (x, x) -> x");
  line "rec-val" (eval_one "let rec x = x in x");
  line "unbound" (eval_one "missing");
  line "miss" (eval_one "match true with false -> 1");
  line "print-int" (exec_initial "print_int true");
  line "print-bool" (exec_initial "print_bool 1");
  line "printed" (exec_initial "print_int 3");
  [%expect
    {|
    mod0 div0
    mod2 1
    div 2
    ne true
    le true
    ge true
    left div0
    right div0
    tuple-l div0
    tuple-r div0
    neg div0
    if div0
    let div0
    and-r div0
    and-l div0
    app div0
    match div0
    and-op div0
    or-op div0
    rec-div div0
    min-div -4611686018427387904
    min-mod 0
    eq-mix prim
    lt-mix prim
    add-mix prim
    if-int prim
    neg-bool prim
    and-int prim
    or-int prim
    eq-len prim
    eq-fun prim
    apply apply
    ctor-few arity
    ctor-many arity
    ctor-tuple arity
    pat-arity arity
    dup-ctor dup-ctor
    dup-bind dup-bind
    rec-val rec
    unbound unbound
    miss match
    print-int prim
    print-bool prim
    printed ()
    |}]

let%expect_test "unexpected tokens" =
  let bad source = line source (eval_one source) in
  bad "1 + let";
  bad "1 + fun";
  bad "1 + match";
  bad "(type)";
  bad "(and)";
  bad "(<>)";
  bad "(<=)";
  bad "(>=)";
  bad "(;;)";
  bad "(mod)";
  bad "let true = 1";
  bad "999999999999999999999";
  bad "(* unclosed";
  [%expect
    {|
    1 + let syntax Expected an expression.
    1 + fun syntax Expected an expression.
    1 + match syntax Expected an expression.
    (type) syntax Expected an expression after `(`.
    (and) syntax Expected an expression after `(`.
    (<>) syntax Expected an expression after `(`.
    (<=) syntax Expected an expression after `(`.
    (>=) syntax Expected an expression after `(`.
    (;;) syntax Expected an expression after `(`.
    (mod) syntax Expected an expression after `(`.
    let true = 1 syntax Expected a binding after `let`.
    999999999999999999999 integer
    (* unclosed comment
    |}]

let%expect_test "printer covers the other operators" =
  let show source =
    match Minml.Parse.expr ~filename:"c.mml" source with
    | Error err -> kind err
    | Ok expr -> Minml.Pretty.expr expr
  in
  print_endline (show "1 <> 2");
  print_endline (show "1 <= 2");
  print_endline (show "1 >= 2");
  print_endline (show "4 / 2");
  print_endline (show "1 mod 2");
  print_endline (show "match (1, true) with _ -> 1 | false -> 0");
  print_endline (show "let rec f x = f x in f");
  (match
     Minml.Parse.program ~filename:"c.mml"
       "type ('a, 'b) pair = Pair of 'a * 'b | Empty"
   with
  | Error err -> print_endline (kind err)
  | Ok prog -> print_endline (Minml.Pretty.program prog));
  [%expect
    {|
    (1 <> 2)
    (1 <= 2)
    (1 >= 2)
    (4 / 2)
    (1 mod 2)
    (match (1, true) with | _ -> 1 | false -> 0)
    (let rec f x = (f x) in f)
    type ('a, 'b) pair = Pair of 'a * 'b | Empty
    |}]

let color_name = function
  | Minml.Error.Auto -> "auto"
  | Minml.Error.Always -> "always"
  | Minml.Error.Never -> "never"

let%expect_test "session flags, missing files, and repl mistakes" =
  let args label argv =
    match Minml.Session.parse_args argv with
    | Error _ -> line label "usage"
    | Ok (Minml.Session.Run (cfg, path)) ->
        Printf.printf "%s run %s %b %b %b %s\n" label path cfg.strict
          cfg.dump_ast cfg.dump_types (color_name cfg.color)
    | Ok (Minml.Session.Check (cfg, path)) ->
        Printf.printf "%s check %s %b %b %b %s\n" label path cfg.strict
          cfg.dump_ast cfg.dump_types (color_name cfg.color)
    | Ok (Minml.Session.Repl cfg) ->
        Printf.printf "%s repl %b %b %b %s\n" label cfg.strict cfg.dump_ast
          cfg.dump_types (color_name cfg.color)
    | Ok Minml.Session.Lsp -> line label "lsp"
  in
  args "flags" [ "run"; "--strict"; "--dump-ast"; "--dump-types"; "file.mml" ];
  args "check" [ "--dump-types"; "check"; "file.mml" ];
  args "repl" [ "repl"; "--dump-ast" ];
  args "color" [ "check"; "--color=always"; "file.mml" ];
  args "color2" [ "check"; "--color"; "never"; "file.mml" ];
  args "bad" [ "--nope" ];
  args "bad-color" [ "check"; "--color=rainbow"; "file.mml" ];
  args "short" [ "run" ];
  let missing =
    Minml.Session.run_file Minml.Session.default "no-such-file.mml"
  in
  line "run-missing" (if missing.status = 1 then "missing" else "other");
  let missing =
    Minml.Session.check_file Minml.Session.default "no-such-file.mml"
  in
  line "check-missing" (if missing.status = 1 then "missing" else "other");
  (match Minml.Session.boot () with
  | Error err -> print_endline (kind err)
  | Ok state ->
      let say text =
        let _, answer = Minml.Session.phrase Minml.Session.default state text in
        Printf.printf "%s %d\n" text answer.status
      in
      say ":load";
      say ":load missing.mml";
      say ":type @@@";
      say ":env");
  [%expect
    {|
    flags run file.mml true true true auto
    check check file.mml false false true auto
    repl repl false true false auto
    color check file.mml false false false always
    color2 check file.mml false false false never
    bad usage
    bad-color usage
    short usage
    run-missing missing
    check-missing missing
    :load 1
    :load missing.mml 1
    :type @@@ 1
    :env 0
    |}]

let%expect_test "rendered edges and a caught exception" =
  let loc file start_line start_col end_line end_col =
    { Minml.Syntax.file; start_line; start_col; end_line; end_col }
  in
  let here = loc "c.mml" 1 1 1 2 in
  (match Minml.Error.protect here (fun () -> failwith "boom") with
  | Ok _ -> print_endline "ok"
  | Error err -> print_endline (kind err));
  let show payload source loc =
    let text = Minml.Error.render ~source (Minml.Error.make payload loc) in
    match String.split_on_char '\n' text with
    | first :: _ -> print_endline first
    | [] -> ()
  in
  show Minml.Error.Nesting_too_deep "1" here;
  show Minml.Error.Recursive_value "1" here;
  show Minml.Error.Bad_primitive "1" here;
  show Minml.Error.Division_by_zero "你 + 1" (loc "u.mml" 1 1 1 2);
  show Minml.Error.Division_by_zero "🙂 + 1" (loc "u.mml" 1 1 1 2);
  show Minml.Error.Division_by_zero "1" (loc "u.mml" 1 0 2 1);
  [%expect
    {|
    unexpected
    Error: Nesting too deep at c.mml, line 1, characters 1-2
    Error: Internal error at c.mml, line 1, characters 1-2
    Error: Internal error at c.mml, line 1, characters 1-2
    Error: Division by zero at u.mml, line 1, characters 1-2
    Error: Division by zero at u.mml, line 1, characters 1-2
    Error: Division by zero at u.mml, lines 1-2, characters 0-1
    |}]
