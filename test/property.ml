(** Ten thousand random cases for parsing, types, and evaluation, plus fuzzing.
*)

let count = 10000

let check name arb prop =
  QCheck.Test.check_exn
    ~rand:(Random.State.make [| 42 |])
    (QCheck.Test.make ~count ~name arb prop)

module Ast = struct
  open Minml.Syntax

  let rec same_expr a b = same_desc a.value b.value

  and same_desc a b =
    match (a, b) with
    | EInt x, EInt y -> x = y
    | EBool x, EBool y -> x = y
    | EUnit, EUnit -> true
    | EVar x, EVar y -> x = y
    | EFun (ps, e), EFun (qs, f) -> same_names ps qs && same_expr e f
    | EApp (f, x), EApp (g, y) -> same_expr f g && same_expr x y
    | ELet (bs, e), ELet (cs, f) | ELet_rec (bs, e), ELet_rec (cs, f) ->
        same_bindings bs cs && same_expr e f
    | EIf (c, t, e), EIf (c', t', e') ->
        same_expr c c' && same_expr t t' && same_expr e e'
    | EBinop (l, op, r), EBinop (l', op', r') ->
        same_expr l l' && op.value = op'.value && same_expr r r'
    | EUnop (op, e), EUnop (op', f) -> op.value = op'.value && same_expr e f
    | ETuple xs, ETuple ys -> same_list xs ys
    | EConstr (n, None), EConstr (m, None) -> n.value = m.value
    | EConstr (n, Some e), EConstr (m, Some f) ->
        n.value = m.value && same_expr e f
    | EMatch (s, arms), EMatch (s', arms') ->
        same_expr s s' && same_arms arms arms'
    | ERecord fs, ERecord gs -> same_field_binds fs gs
    | EField (e, n), EField (f, m) -> same_expr e f && n.value = m.value
    | EUpdate (e, fs), EUpdate (f, gs) ->
        same_expr e f && same_field_binds fs gs
    | ESeq (a, b), ESeq (c, d) -> same_expr a c && same_expr b d
    | ( ( EInt _ | EBool _ | EUnit | EVar _ | EFun _ | EApp _ | ELet _
        | ELet_rec _ | EIf _ | EBinop _ | EUnop _ | ETuple _ | EConstr _
        | EMatch _ | ERecord _ | EField _ | EUpdate _ | ESeq _ ),
        _ ) ->
        false

  and same_list xs ys =
    match (xs, ys) with
    | [], [] -> true
    | x :: xs, y :: ys -> same_expr x y && same_list xs ys
    | _, _ -> false

  and same_field_binds xs ys =
    match (xs, ys) with
    | [], [] -> true
    | x :: xs, y :: ys ->
        x.name.value = y.name.value
        && same_expr x.expr y.expr && same_field_binds xs ys
    | _, _ -> false

  and same_names xs ys =
    match (xs, ys) with
    | [], [] -> true
    | x :: xs, y :: ys -> x.value = y.value && same_names xs ys
    | _, _ -> false

  and same_bindings xs ys =
    match (xs, ys) with
    | [], [] -> true
    | x :: xs, y :: ys ->
        x.name.value = y.name.value
        && same_names x.params y.params
        && same_expr x.body y.body && same_bindings xs ys
    | _, _ -> false

  and same_arms xs ys =
    match (xs, ys) with
    | [], [] -> true
    | x :: xs, y :: ys ->
        same_pat x.pattern y.pattern
        && same_expr x.body y.body && same_arms xs ys
    | _, _ -> false

  and same_pat a b = same_pat_desc a.value b.value

  and same_pat_desc a b =
    match (a, b) with
    | PWildcard, PWildcard -> true
    | PVar x, PVar y -> x = y
    | PInt x, PInt y -> x = y
    | PBool x, PBool y -> x = y
    | PTuple xs, PTuple ys -> same_pats xs ys
    | PConstr (n, None), PConstr (m, None) -> n.value = m.value
    | PConstr (n, Some p), PConstr (m, Some q) ->
        n.value = m.value && same_pat p q
    | (PWildcard | PVar _ | PInt _ | PBool _ | PTuple _ | PConstr _), _ -> false

  and same_pats xs ys =
    match (xs, ys) with
    | [], [] -> true
    | x :: xs, y :: ys -> same_pat x y && same_pats xs ys
    | _, _ -> false
end

module Terms = struct
  type ty = Int | Bool | Unit | Pair of ty * ty | Arrow of ty * ty | Ref of ty

  let rec to_types = function
    | Int -> Minml.Types.Int
    | Bool -> Minml.Types.Bool
    | Unit -> Minml.Types.Unit
    | Pair (a, b) -> Minml.Types.Tuple [ to_types a; to_types b ]
    | Arrow (a, b) -> Minml.Types.Arrow (to_types a, to_types b)
    | Ref a -> Minml.Types.Constr ([ to_types a ], "ref")

  let rec gen_ty fuel =
    let open QCheck.Gen in
    if fuel <= 0 then oneof [ return Int; return Bool; return Unit ]
    else
      oneof_weighted
        [
          (4, oneof [ return Int; return Bool; return Unit ]);
          ( 1,
            map2
              (fun a b -> Pair (a, b))
              (gen_ty (fuel - 1))
              (gen_ty (fuel - 1)) );
          ( 1,
            map2
              (fun a b -> Arrow (a, b))
              (gen_ty (fuel - 1))
              (gen_ty (fuel - 1)) );
          (1, map (fun a -> Ref a) (gen_ty (fuel - 1)));
        ]

  let rec vars_of env ty acc =
    match env with
    | [] -> acc
    | (name, found) :: rest ->
        if found = ty then vars_of rest ty (name :: acc)
        else vars_of rest ty acc

  let rec gen_term env ty fuel =
    let open QCheck.Gen in
    let name = "v" ^ string_of_int (List.length env) in
    let atom =
      match ty with
      | Int -> oneof [ return "0"; return "1"; return "2" ]
      | Bool -> oneof [ return "true"; return "false" ]
      | Unit -> return "()"
      | Pair (a, b) ->
          map2
            (fun x y -> "(" ^ x ^ ", " ^ y ^ ")")
            (gen_term env a 0) (gen_term env b 0)
      | Arrow (a, b) ->
          map
            (fun body -> "(fun " ^ name ^ " -> " ^ body ^ ")")
            (gen_term ((name, a) :: env) b 0)
      | Ref a -> map (fun x -> "(ref " ^ x ^ ")") (gen_term env a 0)
    in
    let from_env =
      match vars_of env ty [] with [] -> [] | names -> [ oneof_list names ]
    in
    if fuel <= 0 then oneof (atom :: from_env)
    else
      let gen_if =
        gen_term env Bool (fuel - 1) >>= fun cond ->
        gen_term env ty (fuel - 1) >>= fun yes ->
        gen_term env ty (fuel - 1) >|= fun no ->
        "(if " ^ cond ^ " then " ^ yes ^ " else " ^ no ^ ")"
      in
      let gen_let =
        gen_term env ty (fuel - 1) >>= fun rhs ->
        gen_term ((name, ty) :: env) ty (fuel - 1) >|= fun body ->
        "(let " ^ name ^ " = " ^ rhs ^ " in " ^ body ^ ")"
      in
      let gen_app =
        gen_term env (Arrow (Int, ty)) (fuel - 1) >>= fun func ->
        gen_term env Int (fuel - 1) >|= fun arg -> "(" ^ func ^ " " ^ arg ^ ")"
      in
      let gen_seq =
        gen_term env Unit (fuel - 1) >>= fun left ->
        gen_term env ty (fuel - 1) >|= fun right ->
        "(" ^ left ^ "; " ^ right ^ ")"
      in
      let specific =
        match ty with
        | Int ->
            [
              map2
                (fun x y -> "(" ^ x ^ " + " ^ y ^ ")")
                (gen_term env Int (fuel - 1))
                (gen_term env Int (fuel - 1));
              map2
                (fun x y -> "(" ^ x ^ " - " ^ y ^ ")")
                (gen_term env Int (fuel - 1))
                (gen_term env Int (fuel - 1));
              map (fun r -> "(!" ^ r ^ ")") (gen_term env (Ref Int) (fuel - 1));
            ]
        | Bool ->
            [
              map2
                (fun x y -> "(" ^ x ^ " = " ^ y ^ ")")
                (gen_term env Int (fuel - 1))
                (gen_term env Int (fuel - 1));
              map2
                (fun x y -> "(" ^ x ^ " < " ^ y ^ ")")
                (gen_term env Int (fuel - 1))
                (gen_term env Int (fuel - 1));
            ]
        | Unit ->
            [
              map2
                (fun r v -> "(" ^ r ^ " := " ^ v ^ ")")
                (gen_term env (Ref Int) (fuel - 1))
                (gen_term env Int (fuel - 1));
            ]
        | Ref a ->
            [ map (fun x -> "(ref " ^ x ^ ")") (gen_term env a (fuel - 1)) ]
        | Pair _ | Arrow _ -> []
      in
      oneof
        ((atom :: from_env) @ [ gen_if; gen_let; gen_app; gen_seq ] @ specific)

  let gen =
    let open QCheck.Gen in
    int_range 0 2 >>= fun fuel ->
    gen_ty 2 >>= fun ty ->
    gen_term [] ty fuel >|= fun source -> (source, ty)

  let arbitrary = QCheck.make ~print:(fun (source, _) -> source) gen
end

let parse_expr source = Minml.Parse.expr ~filename:"gen.mml" source

let round_trip (source, _) =
  match parse_expr source with
  | Error _ -> false
  | Ok expr -> (
      match parse_expr (Minml.Pretty.expr expr) with
      | Error _ -> false
      | Ok again -> Ast.same_expr expr again)

let rec inhabits ty value =
  match (Minml.Types.repr ty, value) with
  | Minml.Types.Int, Minml.Eval.VInt _ -> true
  | Minml.Types.Bool, Minml.Eval.VBool _ -> true
  | Minml.Types.Unit, Minml.Eval.VUnit -> true
  | Minml.Types.Tuple ts, Minml.Eval.VTuple vs -> inhabit_list ts vs
  | Minml.Types.Arrow _, (Minml.Eval.VFun _ | Minml.Eval.VPrim _) -> true
  | Minml.Types.Var _, _ -> true
  | Minml.Types.Constr ([ inner ], "ref"), Minml.Eval.VRef cell ->
      inhabits inner !cell
  | Minml.Types.Constr _, (Minml.Eval.VConstr _ | Minml.Eval.VRecord _) -> true
  | _, _ -> false

and inhabit_list ts vs =
  match (ts, vs) with
  | [], [] -> true
  | t :: ts, v :: vs -> inhabits t v && inhabit_list ts vs
  | _, _ -> false

let compatible inferred expected =
  match Minml.Unify.unify inferred (Terms.to_types expected) with
  | Ok () -> true
  | Error _ -> false

let typed (source, expected) =
  match parse_expr source with
  | Error _ -> None
  | Ok expr -> (
      match Minml.Infer.expr expr with
      | Error _ -> None
      | Ok (ty, _) -> Some (expr, ty, expected))

let preserves sample =
  match typed sample with
  | None -> false
  | Some (expr, ty, expected) ->
      let value_ok =
        match Minml.Eval.expr expr with
        | Ok value -> inhabits ty value
        | Error err -> err.Minml.Error.kind <> Minml.Error.Internal_error
      in
      value_ok && compatible ty expected

let progresses sample =
  match typed sample with
  | None -> false
  | Some (expr, _, _) -> (
      match Minml.Eval.expr expr with
      | Ok _ -> true
      | Error err -> err.Minml.Error.kind <> Minml.Error.Internal_error)

let exercise source =
  match Minml.Parse.program ~filename:"fuzz.mml" source with
  | Error _ -> ()
  | Ok prog -> (
      match Minml.Infer.program prog with
      | Error _ -> ()
      | Ok _ -> ignore (Minml.Eval.program prog))

let no_crash source =
  try
    exercise source;
    true
  with _ -> false

let byte_gen =
  let open QCheck.Gen in
  int_range 0 255 >|= char_of_int

let rec chars n =
  let open QCheck.Gen in
  if n <= 0 then return []
  else
    byte_gen >>= fun c ->
    chars (n - 1) >|= fun cs -> c :: cs

let random_source =
  let open QCheck.Gen in
  int_range 0 40 >>= fun n ->
  chars n >|= fun cs ->
  let bytes = Bytes.create (List.length cs) in
  let rec fill i cs =
    match cs with
    | [] -> ()
    | c :: rest ->
        Bytes.set bytes i c;
        fill (i + 1) rest
  in
  fill 0 cs;
  Bytes.to_string bytes

let seeds =
  [
    "0";
    "1 + 2";
    "fun x -> x";
    "let x = 1 in x";
    "if true then 1 else 2";
    "match true with true -> 1 | false -> 0";
    "(1, true)";
    "(* comment *) 1";
    "type t = A | B of int\nB 1";
  ]

let mutate source =
  let open QCheck.Gen in
  if source = "" then random_source
  else
    int_range 0 3 >>= fun kind ->
    int_range 0 (String.length source - 1) >>= fun i ->
    byte_gen >>= fun ch ->
    let n = String.length source in
    return
      (match kind with
      | 0 -> String.sub source 0 i ^ String.sub source (i + 1) (n - i - 1)
      | 1 ->
          String.sub source 0 i ^ String.make 1 ch ^ String.sub source i (n - i)
      | 2 ->
          String.sub source 0 i ^ String.make 1 ch
          ^ String.sub source (i + 1) (n - i - 1)
      | _ ->
          if i + 1 >= n then source
          else
            String.sub source 0 i
            ^ String.make 1 source.[i + 1]
            ^ String.make 1 source.[i]
            ^ String.sub source (i + 2) (n - i - 2))

let mutated =
  let open QCheck.Gen in
  oneof_list seeds >>= mutate

let%expect_test "parse and print round trip" =
  check "round trip" Terms.arbitrary round_trip;
  [%expect {||}]

let%expect_test "evaluation preserves types" =
  check "preservation" Terms.arbitrary preserves;
  [%expect {||}]

let%expect_test "well typed programs do not hit an internal error" =
  check "progress" Terms.arbitrary progresses;
  [%expect {||}]

let%expect_test "random source never raises" =
  check "fuzz"
    (QCheck.make ~print:(fun s -> String.escaped s) random_source)
    no_crash;
  [%expect {||}]

let%expect_test "mutated source never raises" =
  check "mutate"
    (QCheck.make ~print:(fun s -> String.escaped s) mutated)
    no_crash;
  [%expect {||}]

let nest_parens n =
  let buf = Buffer.create ((2 * n) + 1) in
  for _ = 1 to n do
    Buffer.add_char buf '('
  done;
  Buffer.add_char buf '1';
  for _ = 1 to n do
    Buffer.add_char buf ')'
  done;
  Buffer.contents buf

let nest_lets n =
  let buf = Buffer.create (n * 24) in
  for i = 1 to n do
    Printf.bprintf buf "let x%d = %d in " i (i mod 50)
  done;
  Buffer.add_char buf '0';
  Buffer.contents buf

let nest_funs n =
  let buf = Buffer.create (n * 16) in
  for i = 1 to n do
    Printf.bprintf buf "fun x%d -> " i
  done;
  Printf.bprintf buf "x%d" n;
  Buffer.contents buf

let classify (err : Minml.Error.t) =
  match err.payload with
  | Minml.Error.Nesting_too_deep -> "clean"
  | _ -> "error"

let deep label source =
  try
    match Minml.Parse.expr ~filename:"deep.mml" source with
    | Error err -> print_endline (label ^ " " ^ classify err)
    | Ok expr -> (
        match Minml.Infer.expr expr with
        | Error err -> print_endline (label ^ " " ^ classify err)
        | Ok _ -> print_endline (label ^ " ok"))
  with exn -> print_endline (label ^ " CRASH " ^ Printexc.to_string exn)

let%expect_test "ten thousand nested expressions stay caught" =
  deep "parens" (nest_parens 10000);
  deep "lets" (nest_lets 10000);
  deep "funs" (nest_funs 10000);
  [%expect {|
    parens ok
    lets ok
    funs ok
  |}]
