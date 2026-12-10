(** Stretch 18 regression tests. The coverage run found operators, patterns,
    printers, and error paths that no test reached on one backend or the other.
    Every program here runs on the interpreter and the VM, each with and without
    [--opt], and all four must agree. *)

open Minml

let base = Session.default

let configs =
  [
    ("interp", base);
    ("interp+opt", { base with opt = true });
    ("vm", { base with backend = Session.Vm });
    ("vm+opt", { base with backend = Session.Vm; opt = true });
  ]

let run cfg source = Session.run_source cfg ~filename:"t.mml" source

let first_line s =
  match String.split_on_char '\n' (String.trim s) with
  | line :: _ -> line
  | [] -> ""

let one_line s = String.concat " ; " (String.split_on_char '\n' (String.trim s))

(* All four configurations must give the same status, stdout, and stderr. *)
let agree label source =
  let results = List.map (fun (name, cfg) -> (name, run cfg source)) configs in
  let same (a : Session.answer) (b : Session.answer) =
    a.status = b.status && a.stdout = b.stdout && a.stderr = b.stderr
  in
  match results with
  | [] -> ()
  | (_, first) :: rest ->
      if List.for_all (fun (_, r) -> same first r) rest then
        Printf.printf "%s: %s%s\n" label (one_line first.stdout)
          (if first.status = 0 then ""
           else
             Printf.sprintf " [status %d] %s" first.status
               (first_line first.stderr))
      else (
        Printf.printf "%s: DISAGREE\n" label;
        List.iter
          (fun (name, (r : Session.answer)) ->
            Printf.printf "  %s -> %d | %s | %s\n" name r.status
              (one_line r.stdout) (first_line r.stderr))
          results)

let%expect_test "arithmetic and comparison agree on every backend" =
  List.iter
    (fun (label, source) -> agree label source)
    [
      ("precedence", "1 + 2 * 3 - 4");
      ("division", "(7 / 2, 7 mod 3, 0 - 7 / 2)");
      ("negation", "(-5 + 2, -(3 * 2), - 4)");
      ("int comparisons", "(1 < 2, 1 <= 1, 2 > 3, 3 >= 3, 1 = 1, 1 <> 1)");
      ("63-bit wrap", "4611686018427387903 + 1");
      ("constant folding", "(1 < 2, 2 <= 2, 3 > 4, 4 >= 4, 1 <> 2, 2 = 3)");
      ("folded bool and unit", "(true = true, true <> true, () = (), () <> ())");
      ("fold div and mod", "7 / 2 + 7 mod 2 + 0 * 5");
      ("division by zero", "1 / 0");
      ("mod by zero", "5 mod 0");
      ("division by zero in a call", "let f x = 1 / x in f 0");
    ];
  [%expect
    {|
    precedence: 3
    division: (3, 1, -3)
    negation: (-3, -6, -4)
    int comparisons: (true, true, false, true, true, false)
    63-bit wrap: -4611686018427387904
    constant folding: (true, true, false, true, true, false)
    folded bool and unit: (true, false, true, false)
    fold div and mod: 4
    division by zero:  [status 1] Error: Division by zero at t.mml, line 1, characters 3-4
    mod by zero:  [status 1] Error: Division by zero at t.mml, line 1, characters 3-6
    division by zero in a call:  [status 1] Error: Division by zero at t.mml, line 1, characters 13-14
    |}]

let%expect_test "short-circuit operators agree on every backend" =
  List.iter
    (fun (label, source) -> agree label source)
    [
      ("and or", "(true && false, true || false, false && true, false || false)");
      ("and skips right", "false && (1 / 0 = 0)");
      ("or skips right", "true || (1 / 0 = 0)");
      ("and evaluates right", "true && (1 / 0 = 0)");
      ("or evaluates right", "false || (1 / 0 = 0)");
      ("nested", "(1 < 2 && 2 < 3) || (1 / 0 = 0)");
    ];
  [%expect
    {|
    and or: (false, true, false, false)
    and skips right: false
    or skips right: true
    and evaluates right:  [status 1] Error: Division by zero at t.mml, line 1, characters 12-13
    or evaluates right:  [status 1] Error: Division by zero at t.mml, line 1, characters 13-14
    nested: true
    |}]

let%expect_test "structural equality agrees on every backend" =
  List.iter
    (fun (label, source) -> agree label source)
    [
      ("tuples", "((1, 2) = (1, 2), (1, 2) = (1, 3), (1, 2) <> (1, 3))");
      ("lists", "(Cons (1, Nil) = Cons (1, Nil), Cons (1, Nil) = Nil)");
      ( "lists differ in tail",
        "Cons (1, Cons (2, Nil)) = Cons (1, Cons (3, Nil))" );
      ( "options",
        "(Some 1 = None, None = None, Some 1 = Some 1, Some 1 = Some 2)" );
      ( "records",
        "type point = { x : int; y : int };;\n\
         ({ x = 1; y = 2 } = { x = 1; y = 2 }, { x = 1; y = 2 } = { x = 1; y = \
         3 })" );
      ("refs compare contents", "(ref 1 = ref 1, ref 1 = ref 2)");
      ( "nested",
        "((1, Some (2, true)) = (1, Some (2, true)), Some (1, 2) = Some (1, 3))"
      );
      ("functions are not comparable", "(fun x -> x) = (fun x -> x)");
    ];
  [%expect
    {|
    tuples: (true, false, true)
    lists: (true, false)
    lists differ in tail: false
    options: (false, true, true, false)
    records: (true, false)
    refs compare contents: (true, false)
    nested: (true, false)
    functions are not comparable:  [status 1] Error: Internal error at t.mml, line 1, characters 14-15
    |}]

let%expect_test "patterns agree on every backend" =
  List.iter
    (fun (label, source) -> agree label source)
    [
      ("int literals", "match 3 with 0 -> 10 | 3 -> 30 | _ -> 0");
      ("int falls through", "match 9 with 0 -> 10 | 3 -> 30 | n -> n + 1");
      ( "bools",
        "((match true with true -> 1 | false -> 0), (match false with true -> \
         1 | false -> 0))" );
      ( "tuple and literals",
        "match (1, true) with (1, false) -> 0 | (1, true) -> 1 | _ -> 2" );
      ( "nested constructors",
        "match Cons (1, Cons (2, Nil)) with Cons (_, Cons (x, Nil)) -> x | _ \
         -> 0" );
      ( "option in tuple",
        "match (Some 1, None) with (Some a, None) -> a | _ -> 0" );
      ("variable binds whole", "match (1, 2) with p -> p");
      ("match failure", "match 1 with 0 -> 0");
      ("match failure in tuple", "match (1, 2) with (0, _) -> 0");
      ("arm order", "match 1 with _ -> 1 | 1 -> 2");
    ];
  [%expect
    {|
    int literals: 30
    int falls through: 10
    bools: (1, 0)
    tuple and literals: 1
    nested constructors: 2
    option in tuple: 1
    variable binds whole: (1, 2)
    match failure:  [status 1] Warning: Non-exhaustive match at t.mml, line 1, characters 1-20
    match failure in tuple:  [status 1] Warning: Non-exhaustive match at t.mml, line 1, characters 1-30
    arm order: 1
    |}]

let%expect_test "records, references, and sequences agree on every backend" =
  List.iter
    (fun (label, source) -> agree label source)
    [
      ( "record access and update",
        "type point = { x : int; y : int };;\n\
         let p = { x = 1; y = 2 };;\n\
         ({ p with x = 5 }.x + p.y, p)" );
      ("record order", "type point = { x : int; y : int };;\n{ y = 2; x = 1 }");
      ( "polymorphic record",
        "type 'a box = { value : 'a; label : int };;\n\
         let b = { label = 1; value = true };;\n\
         (b.value, b.label, { b with label = 9 })" );
      ("ref cell", "let r = ref 0 in r := !r + 5; !r");
      ("ref prints", "ref 3");
      ( "counter closure",
        "let counter = let c = ref 0 in fun u -> c := !c + 1; !c;;\n\
         (counter (), counter (), counter ())" );
      ("several refs", "let a = ref 1 and b = ref 2 in a := !b; (!a, !b)");
      ("sequence", "let r = ref 0 in (r := 1; r := !r + 1; !r)");
      ("sequence warns", "1; 2");
      ( "polymorphic ref stays weak",
        "let r = ref Nil;;\nr := Cons (1, Nil);;\n!r" );
    ];
  [%expect
    {|
    record access and update: (7, { x = 1; y = 2 })
    record order: { x = 1; y = 2 }
    polymorphic record: (true, 1, { value = true; label = 9 })
    ref cell: 5
    ref prints: ref 3
    counter closure: (1, 2, 3)
    several refs: (2, 2)
    sequence: 2
    sequence warns: 2
    polymorphic ref stays weak: () ; Cons (1, Nil)
    |}]

let%expect_test "functions, recursion, and types agree on every backend" =
  List.iter
    (fun (label, source) -> agree label source)
    [
      ("currying", "let add x y = x + y in let inc = add 1 in inc 41");
      ( "mutual recursion",
        "let rec even n = if n = 0 then true else odd (n - 1)\n\
         and odd n = if n = 0 then false else even (n - 1) in (even 10, odd 7)"
      );
      ( "mutual types",
        "type 'a tree = Leaf | Node of 'a * 'a forest\n\
         and 'a forest = Empty | Trees of 'a tree * 'a forest;;\n\
         let rec size_t t = match t with Leaf -> 0 | Node (_, f) -> 1 + size_f f\n\
         and size_f f = match f with Empty -> 0 | Trees (t, r) -> size_t t + \
         size_f r;;\n\
         size_t (Node (1, Trees (Node (2, Empty), Empty)))" );
      (* Found by this suite: the VM leaked one closure per extra name a
         function mentions from its own [let rec] group. *)
      ( "three-way group inside an expression",
        "1 + (let rec a n = if n = 0 then 1 else b (n - 1) + c (n - 1)\n\
         and b n = if n = 0 then 2 else a (n - 1) + c (n - 1)\n\
         and c n = if n = 0 then 3 else a (n - 1) + b (n - 1) in a 3) * 2" );
      ( "tail loop",
        "let rec loop n acc = if n = 0 then acc else loop (n - 1) (acc + n) in \
         loop 100000 0" );
      ("prelude map", "map (fun x -> x * 2) (Cons (1, Cons (2, Nil)))");
      ( "prelude folds",
        "let xs = Cons (1, Cons (2, Cons (3, Nil))) in (fold_left (fun a x -> \
         a + x) 0 xs, fold_right (fun x a -> x + a) xs 0, length xs, rev xs, \
         append xs xs, filter (fun x -> x > 1) xs)" );
      ("prelude pairs", "(fst (1, true), snd (1, true), not true)");
      ("inline let", "let f = fun x -> let y = x + 1 in y * 2 in f 3 + f 4");
      ( "inline match",
        "let g = fun p -> match p with (a, b) -> a + b in g (1, 2) + g (3, 4)"
      );
      ( "inline let rec",
        "let h = fun x -> let rec loop n = if n = 0 then x else loop (n - 1) \
         in loop 3 in h 5 + h 6" );
      ( "inline shadows",
        "let x = 1 in let f = fun y -> let x = 10 in x + y in f x + x" );
      ( "closure captures",
        "let k = 10 in let f = fun x -> fun y -> x + y + k in f 1 2" );
      ("value of type", "type t = A | B of int;;\n(A, B 1)");
      ( "nested constructor printing",
        "(Some (Some 1), Some (1, 2), Some (Some None))" );
      ( "constructors holding records, refs, and functions",
        "type point = { x : int; y : int };;\n\
         (Some { x = 1; y = 2 }, Some (ref 1), Some (fun x -> x))" );
      ("print builtins", "print_int 42;;\nprint_bool true");
    ];
  [%expect
    {|
    currying: 42
    mutual recursion: (true, true)
    mutual types: 2
    three-way group inside an expression: 35
    tail loop: 5000050000
    prelude map: Cons (2, Cons (4, Nil))
    prelude folds: (6, 6, 3, Cons (3, Cons (2, Cons (1, Nil))), Cons (1, Cons (2, Cons (3, Cons (1, Cons (2, Cons (3, Nil)))))), Cons (2, Cons (3, Nil)))
    prelude pairs: (1, true, false)
    inline let: 18
    inline match: 10
    inline let rec: 11
    inline shadows: 12
    closure captures: 13
    value of type: (A, B 1)
    nested constructor printing: (Some (Some 1), Some (1, 2), Some (Some None))
    constructors holding records, refs, and functions: (Some ({ x = 1; y = 2 }), Some (ref 1), Some (<fun>))
    print builtins: 42true() ; ()
    |}]

let%expect_test "strict mode agrees on every backend" =
  let source = "match Some 1 with Some x -> x" in
  List.iter
    (fun (name, cfg) ->
      let r = run { cfg with Session.strict = true } source in
      Printf.printf "%s: status=%d stdout=%S\n" name r.status r.stdout)
    configs;
  [%expect
    {|
    interp: status=1 stdout=""
    interp+opt: status=1 stdout=""
    vm: status=1 stdout=""
    vm+opt: status=1 stdout=""
    |}]

(* ---------- dumps ---------- *)

let dump_source =
  "type point = { x : int; y : int };;\n\
   let p = { x = 1; y = 2 };;\n\
   let r = ref 0;;\n\
   let rec f n = if n = 0 then 0 else n + f (n - 1);;\n\
   r := !r + f 3;\n\
   ((match p.x with 0 -> 1 | 1 -> 2 | _ -> 3), (match true with true -> 1 | \
   false -> 0), -p.y, 7 / 2 - 1 * 2 + 3 mod 2)"

(* Only the user's part of the dump; the prelude comes first. *)
let tail_lines n text =
  let lines = String.split_on_char '\n' (String.trim text) in
  let drop = max 0 (List.length lines - n) in
  List.filteri (fun i _ -> i >= drop) lines

let%expect_test "--dump-core prints every Core construct" =
  let r =
    run
      { base with dump_core = true; opt = false }
      "let g = fun x -> (x, ref x);;\ng 1"
  in
  List.iter print_endline (tail_lines 6 r.stdout);
  let r = run { base with dump_core = true } dump_source in
  List.iter print_endline (tail_lines 12 r.stdout);
  print_string r.stderr;
  [%expect
    {|
    let fst/42 = (fun pair/40 -> (match pair/40 with (x/41, _) -> x/41))
    let snd/45 = (fun pair/43 -> (match pair/43 with (_, y/44) -> y/44))
    let not/47 = (fun b/46 -> (if b/46 then false else true))
    let g/49 = (fun x/48 -> (x/48, (ref/2 x/48)))
    (g/49 1)
    (1, ref 1)
    let rec length/25 = (fun xs/26 -> (match xs/26 with Nil#0 -> 0 | Cons#1 (_, rest/27) -> +(1, (length/25 rest/27))))
    let rec append/28 = (fun xs/29 -> (fun ys/30 -> (match xs/29 with Nil#0 -> ys/30 | Cons#1 (x/31, rest/32) -> Cons#1 (x/31, ((append/28 rest/32) ys/30)))))
    let rev/39 = (fun xs/33 -> (let rec loop/34 = (fun xs/35 -> (fun acc/36 -> (match xs/35 with Nil#0 -> acc/36 | Cons#1 (x/37, rest/38) -> ((loop/34 rest/38) Cons#1 (x/37, acc/36))))) in ((loop/34 xs/33) Nil#0)))
    let fst/42 = (fun pair/40 -> (match pair/40 with (x/41, _) -> x/41))
    let snd/45 = (fun pair/43 -> (match pair/43 with (_, y/44) -> y/44))
    let not/47 = (fun b/46 -> (if b/46 then false else true))
    type …
    let p/48 = { x = 1; y = 2 }
    let r/49 = (ref/2 0)
    let rec f/50 = (fun n/51 -> (if =(n/51, 0) then 0 else +(n/51, (f/50 -(n/51, 1)))))
    (:=(r/49, +(!(r/49), (f/50 3))); ((match (p/48).x#0 with 0 -> 1 | 1 -> 2 | _ -> 3), (match true with true -> 1 | false -> 0), neg((p/48).y#1), +(-(/(7, 2), *(1, 2)), mod(3, 2))))
    (2, 1, -2, 2)
    |}]

let%expect_test "--dump-bytecode prints every instruction the compiler emits" =
  let r =
    run { base with backend = Session.Vm; dump_bytecode = true } dump_source
  in
  let lines = tail_lines 60 r.stdout in
  List.iter print_endline lines;
  print_string r.stderr;
  [%expect
    {|
     485  CONST_UNIT
     486  POP
     487  LOAD 14
     488  LOAD 14
     489  DEREF
     490  LOAD 15
     491  CONST_INT 3
     492  CALL
     493  ADD
     494  ASSIGN
     495  POP
     496  LOAD 13
     497  GET_FIELD 0
     498  STORE 16
     499  LOAD 16
     500  SWITCH_INT [0->0,1->3] default=6
     501  POP
     502  CONST_INT 1
     503  JUMP 6
     504  POP
     505  CONST_INT 2
     506  JUMP 3
     507  POP
     508  CONST_INT 3
     509  JUMP 0
     510  CONST_BOOL true
     511  STORE 17
     512  LOAD 17
     513  SWITCH_BOOL t=0 f=7
     514  POP
     515  LOAD 17
     516  CONST_BOOL true
     517  EQ
     518  JUMP_IF_FALSE 0
     519  CONST_INT 1
     520  JUMP 7
     521  POP
     522  LOAD 17
     523  CONST_BOOL false
     524  EQ
     525  JUMP_IF_FALSE 0
     526  CONST_INT 0
     527  JUMP 0
     528  LOAD 13
     529  GET_FIELD 1
     530  NEG
     531  CONST_INT 7
     532  CONST_INT 2
     533  DIV
     534  CONST_INT 1
     535  CONST_INT 2
     536  MUL
     537  SUB
     538  CONST_INT 3
     539  CONST_INT 2
     540  MOD
     541  ADD
     542  MAKE_TUPLE 4
     543  HALT
    (2, 1, -2, 2)
    |}]

let%expect_test "--dump-ast and --dump-types print types, patterns, and records"
    =
  let source =
    "type ('a, 'b) pair = P of 'a * 'b;;\n\
     type shape = F of (int -> int) | G of int * (int * int) | H of int list;;\n\
     type rec_t = { f : int -> int; g : bool; h : int list };;\n\
     match (1, true) with (n, true) -> n | (0, _) -> 0 | _ -> 1;;\n\
     match Some (1, 2) with Some (a, b) -> a + b | None -> 0"
  in
  let r = run { base with dump_ast = true; dump_types = true } source in
  print_string r.stdout;
  print_string r.stderr;
  [%expect
    {|
    type ('a, 'b) pair = P of 'a * 'b
    type shape = F of int -> int | G of int * (int * int) | H of int list
    type rec_t = { f : int -> int; g : bool; h : int list }
    (match (1, true) with | (n, true) -> n | (0, _) -> 0 | _ -> 1)
    (match (Some (1, 2)) with | Some (a, b) -> (a + b) | None -> 0)
    int
    int
    1
    3
    |}]

(* ---------- command line ---------- *)

let show_request = function
  | Ok (Session.Run (c, f)) ->
      Printf.sprintf "run %s opt=%b vm=%b core=%b bytecode=%b strict=%b" f c.opt
        (c.backend = Session.Vm) c.dump_core c.dump_bytecode c.strict
  | Ok (Session.Check (_, f)) -> "check " ^ f
  | Ok (Session.Repl _) -> "repl"
  | Ok Session.Lsp -> "lsp"
  | Error _ -> "usage error"

let%expect_test "argument parsing" =
  List.iter
    (fun args ->
      Printf.printf "%-62s -> %s\n" (String.concat " " args)
        (show_request (Session.parse_args args)))
    [
      [
        "run";
        "--opt";
        "--dump-core";
        "--dump-bytecode";
        "--backend";
        "vm";
        "f.mml";
      ];
      [ "run"; "--backend=interpreter"; "f.mml" ];
      [ "run"; "--backend=vm"; "--strict"; "f.mml" ];
      [ "run"; "--backend=zzz"; "f.mml" ];
      [ "run"; "--backend"; "zzz"; "f.mml" ];
      [ "run"; "--backend" ];
      [ "run"; "--color=auto"; "f.mml" ];
      [ "run"; "--color=sometimes"; "f.mml" ];
      [ "check"; "f.mml" ];
      [ "repl" ];
      [ "lsp" ];
      [ "lsp"; "extra" ];
      [ "run" ];
      [];
    ];
  [%expect
    {|
    run --opt --dump-core --dump-bytecode --backend vm f.mml       -> run f.mml opt=true vm=true core=true bytecode=true strict=false
    run --backend=interpreter f.mml                                -> run f.mml opt=false vm=false core=false bytecode=false strict=false
    run --backend=vm --strict f.mml                                -> run f.mml opt=false vm=true core=false bytecode=false strict=true
    run --backend=zzz f.mml                                        -> usage error
    run --backend zzz f.mml                                        -> usage error
    run --backend                                                  -> usage error
    run --color=auto f.mml                                         -> run f.mml opt=false vm=false core=false bytecode=false strict=false
    run --color=sometimes f.mml                                    -> usage error
    check f.mml                                                    -> check f.mml
    repl                                                           -> repl
    lsp                                                            -> lsp
    lsp extra                                                      -> usage error
    run                                                            -> usage error
                                                                   -> usage error
    |}]

(* ---------- pattern checker witnesses ---------- *)

let warnings_of source =
  let r = Session.check_source base ~filename:"t.mml" source in
  String.split_on_char '\n' r.stderr
  |> List.filter (fun l ->
      let has p =
        let n = String.length p in
        let rec go i =
          i + n <= String.length l && (String.sub l i n = p || go (i + 1))
        in
        go 0
      in
      has "Warning" || has "Missing" || has "missing" || has "never"
      || has "e.g.")

let%expect_test "witnesses for every kind of missing pattern" =
  List.iter
    (fun (label, source) ->
      Printf.printf "== %s\n" label;
      List.iter print_endline (warnings_of source))
    [
      ("bool", "match true with true -> 1");
      ("unit in tuple", "match ((), 1) with (_, 0) -> 0");
      ( "tuple of bools",
        "match (true, false) with (true, true) -> 1 | (false, _) -> 2" );
      ("int", "match 1 with 0 -> 0 | 1 -> 1");
      ( "nested constructor",
        "match Some (Some 1) with Some (Some _) -> 1 | None -> 0" );
      ( "list tail",
        "match Cons (1, Nil) with Cons (_, Cons (_, _)) -> 1 | Nil -> 0" );
      ("redundant bool", "match true with true -> 1 | false -> 2 | true -> 3");
      ("redundant after wildcard", "match 1 with _ -> 1 | 2 -> 2");
    ];
  [%expect
    {|
    == bool
    Warning: Non-exhaustive match at t.mml, line 1, characters 1-26
      Missing pattern: false
    == unit in tuple
    Warning: Non-exhaustive match at t.mml, line 1, characters 1-31
      Missing pattern: ((), 1)
    == tuple of bools
    Warning: Non-exhaustive match at t.mml, line 1, characters 1-61
      Missing pattern: (true, false)
    == int
    Warning: Non-exhaustive match at t.mml, line 1, characters 1-29
      Missing pattern: 2
    == nested constructor
    Warning: Non-exhaustive match at t.mml, line 1, characters 1-56
      Missing pattern: Some (None)
    == list tail
    Warning: Non-exhaustive match at t.mml, line 1, characters 1-63
      Missing pattern: Cons (0, Nil)
    == redundant bool
    Warning: Redundant pattern at t.mml, line 1, characters 42-46
    == redundant after wildcard
    Warning: Redundant pattern at t.mml, line 1, characters 23-24
    |}]

(* ---------- the VM on malformed bytecode ---------- *)

let loc : Syntax.location =
  { file = "t.mml"; start_line = 1; start_col = 1; end_line = 1; end_col = 2 }

let chunk code : Bytecode.chunk =
  { code; locs = Array.make (Array.length code) loc; main_locals = 2 }

let outcome code =
  match Vm.run ~max_frames:100 (chunk code) with
  | Ok values ->
      "ok [" ^ String.concat "; " (List.map Vm.show_value values) ^ "]"
  | Error err -> "error: " ^ first_line (Error.message err)
  | exception exn -> "RAISED " ^ Printexc.to_string exn

let%expect_test "the VM reports malformed bytecode as errors, never exceptions"
    =
  let open Bytecode in
  List.iter
    (fun (label, code) -> Printf.printf "%-28s %s\n" label (outcome code))
    [
      ("pop on empty stack", [| Pop; Halt |]);
      ("add bool and int", [| Const_bool true; Const_int 1; Add; Halt |]);
      ("negate a bool", [| Const_bool true; Neg; Halt |]);
      ("compare bool with int", [| Const_bool true; Const_int 1; Lt; Halt |]);
      ("eq on mixed values", [| Const_bool true; Const_int 1; Eq; Halt |]);
      ("load a missing slot", [| Load 9; Halt |]);
      ("store to a missing slot", [| Const_int 1; Store 9; Halt |]);
      ("load_free without a closure", [| Load_free 0; Halt |]);
      ("call an int", [| Const_int 1; Const_int 2; Call; Halt |]);
      ("tail call an int", [| Const_int 1; Const_int 2; Tail_call; Halt |]);
      ("jump out of range", [| Jump 100; Halt |]);
      ("branch on an int", [| Const_int 1; Jump_if_false 0; Halt |]);
      ( "closure with missing frees",
        [| Make_closure { entry = 0; frees = 3; locals = 1 }; Halt |] );
      ("negative tuple", [| Make_tuple (-1); Halt |]);
      ("tuple from empty stack", [| Make_tuple 2; Halt |]);
      ("field of an int", [| Const_int 1; Get_field 0; Halt |]);
      ( "field out of range",
        [| Const_int 1; Const_int 2; Make_tuple 2; Get_field 5; Halt |] );
      ("constructor argument of an int", [| Const_int 1; Constr_arg; Halt |]);
      ("is_constr on an int", [| Const_int 1; Is_constr 0; Halt |]);
      ( "switch_constr on an int",
        [| Const_int 1; Switch_constr { cases = []; default_off = 0 }; Halt |]
      );
      ( "switch_int on a bool",
        [| Const_bool true; Switch_int { cases = []; default_off = 0 }; Halt |]
      );
      ( "switch_bool on an int",
        [| Const_int 1; Switch_bool { true_off = 0; false_off = 0 }; Halt |] );
      ("match_fail", [| Match_fail |]);
      ("deref an int", [| Const_int 1; Deref; Halt |]);
      ("assign to an int", [| Const_int 1; Const_int 2; Assign; Halt |]);
      ("record from empty stack", [| Make_record [| "a" |]; Halt |]);
      ("set_free on an int", [| Const_int 1; Const_int 2; Set_free 0; Halt |]);
      ("return with no frame", [| Const_int 1; Return |]);
      ("running off the end", [| Const_int 1 |]);
      ("empty program", [||]);
    ];
  [%expect
    {|
    pop on empty stack           error: Internal error This is a bug: an unexpected exception escaped: vm: value stack underflow
    add bool and int             error: Internal error This is a type-checker bug: a primitive was used at the wrong type.
    negate a bool                error: Internal error This is a type-checker bug: a primitive was used at the wrong type.
    compare bool with int        error: Internal error This is a type-checker bug: a primitive was used at the wrong type.
    eq on mixed values           ok [false]
    load a missing slot          error: Internal error This is a bug: an unexpected exception escaped: vm: bad local
    store to a missing slot      error: Internal error This is a bug: an unexpected exception escaped: vm: bad local store
    load_free without a closure  error: Internal error This is a bug: an unexpected exception escaped: vm: Load_free without closure
    call an int                  error: Internal error This is a type-checker bug: a non-function was applied.
    tail call an int             error: Internal error This is a type-checker bug: a non-function was applied.
    jump out of range            error: Internal error This is a bug: an unexpected exception escaped: vm: ip out of range
    branch on an int             error: Internal error This is a type-checker bug: a primitive was used at the wrong type.
    closure with missing frees   error: Internal error This is a bug: an unexpected exception escaped: vm: value stack underflow
    negative tuple               error: Internal error This is a bug: an unexpected exception escaped: vm: negative tuple
    tuple from empty stack       error: Internal error This is a bug: an unexpected exception escaped: vm: value stack underflow
    field of an int              error: Internal error This is a type-checker bug: a primitive was used at the wrong type.
    field out of range           error: Internal error This is a bug: an unexpected exception escaped: vm: Get_field out of range
    constructor argument of an int error: Internal error This is a bug: an unexpected exception escaped: vm: Constr_arg on non-constr
    is_constr on an int          ok [false]
    switch_constr on an int      ok [1]
    switch_int on a bool         ok [true]
    switch_bool on an int        error: Internal error This is a type-checker bug: a primitive was used at the wrong type.
    match_fail                   error: Match failure Match failure.
    deref an int                 error: Internal error This is a type-checker bug: a primitive was used at the wrong type.
    assign to an int             error: Internal error This is a type-checker bug: a primitive was used at the wrong type.
    record from empty stack      error: Internal error This is a bug: an unexpected exception escaped: vm: value stack underflow
    set_free on an int           error: Internal error This is a bug: an unexpected exception escaped: vm: Set_free on non-closure
    return with no frame         ok [1]
    running off the end          error: Internal error This is a bug: an unexpected exception escaped: vm: ip out of range
    empty program                error: Internal error This is a bug: an unexpected exception escaped: vm: ip out of range
    |}]

let%expect_test "the VM implements the reserved string and char instructions" =
  let open Bytecode in
  List.iter
    (fun (label, code) -> Printf.printf "%-28s %s\n" label (outcome code))
    [
      ("string literal", [| Const_string "hey"; Halt |]);
      ("char literal", [| Const_char 'a'; Halt |]);
      ("string_len", [| Const_string "hey"; String_len; Halt |]);
      ("string_get", [| Const_string "hey"; Const_int 1; String_get; Halt |]);
      ( "string_get out of range",
        [| Const_string "hey"; Const_int 9; String_get; Halt |] );
      ( "string_get negative",
        [| Const_string "hey"; Const_int (-1); String_get; Halt |] );
      ("char_code", [| Const_char 'a'; Char_code; Halt |]);
      ("char_chr", [| Const_int 98; Char_chr; Halt |]);
      ("char_chr out of range", [| Const_int 999; Char_chr; Halt |]);
      ("string_len of an int", [| Const_int 1; String_len; Halt |]);
      ("ref and deref", [| Const_int 7; Ref; Deref; Halt |]);
      ("assign through a ref", [| Const_int 1; Ref; Const_int 5; Assign; Halt |]);
      ("string equality", [| Const_string "a"; Const_string "a"; Eq; Halt |]);
      ("char inequality", [| Const_char 'a'; Const_char 'b'; Ne; Halt |]);
    ];
  [%expect
    {|
    string literal               ok ["hey"]
    char literal                 ok ['a']
    string_len                   ok [3]
    string_get                   ok ['e']
    string_get out of range      error: Index out of bounds index out of bounds
    string_get negative          error: Index out of bounds index out of bounds
    char_code                    ok [97]
    char_chr                     ok ['b']
    char_chr out of range        error: Index out of bounds index out of bounds
    string_len of an int         error: Internal error This is a type-checker bug: a primitive was used at the wrong type.
    ref and deref                ok [7]
    assign through a ref         ok [()]
    string equality              ok [true]
    char inequality              ok [true]
    |}]
