(** Values live in slots so a [let rec] closure can see its own binding. The
    slot starts empty and is filled once the right-hand side is a value. Tail
    positions call [eval] with nothing left to do after the call. *)

open Syntax

type env = (string * value option ref) list
and prim = Print_int | Print_bool

and value =
  | VInt of int
  | VBool of bool
  | VUnit
  | VTuple of value list
  | VConstr of string * value option
  | VFun of env * string list * expr
  | VPrim of prim

type world = { env : env; constrs : (string * int) list }

let output = ref print_string
let write text = !output text

let with_output write_text run =
  let saved = !output in
  output := write_text;
  let result = run () in
  output := saved;
  result

let empty = { env = []; constrs = [] }
let slot value = (ref (Some value) : value option ref)

let initial =
  {
    env =
      [
        ("print_bool", slot (VPrim Print_bool));
        ("print_int", slot (VPrim Print_int));
      ];
    constrs = [];
  }

let fail payload loc = Error (Error.make payload loc)
let push env name v = (name, ref (Some v)) :: env

let rec find_slot env name =
  match env with
  | [] -> None
  | (found, slot) :: rest ->
      if found = name then Some slot else find_slot rest name

let lookup env name loc =
  match find_slot env name with
  | None ->
      fail (Error.Unbound { sort = Error.Value; name; suggestion = None }) loc
  | Some slot -> (
      match !slot with None -> fail Error.Recursive_value loc | Some v -> Ok v)

let rec find_constr constrs name =
  match constrs with
  | [] -> None
  | (found, arity) :: rest ->
      if found = name then Some arity else find_constr rest name

let rec mem name = function
  | [] -> false
  | found :: rest -> found = name || mem name rest

let rec check_pat seen pat =
  match pat.value with
  | PVar name ->
      if mem name seen then fail (Error.Duplicate_binding name) pat.loc
      else Ok (name :: seen)
  | PTuple pats -> check_pats seen pats
  | PConstr (_, Some inner) -> check_pat seen inner
  | PWildcard | PInt _ | PBool _ | PConstr (_, None) -> Ok seen

and check_pats seen pats =
  match pats with
  | [] -> Ok seen
  | pat :: rest -> (
      match check_pat seen pat with
      | Error _ as err -> err
      | Ok seen -> check_pats seen rest)

type found = No | Yes of env | Problem of Error.t

let rec match_pat env pat v =
  match (pat.value, v) with
  | PWildcard, _ -> Yes env
  | PVar name, _ -> Yes (push env name v)
  | PInt n, VInt m -> if n = m then Yes env else No
  | PBool b, VBool c -> if b = c then Yes env else No
  | PTuple pats, VTuple items -> match_pairs env pats items
  | PConstr (name, None), VConstr (cname, None) ->
      if name.value = cname then Yes env else No
  | PConstr (name, Some inner), VConstr (cname, Some arg) ->
      if name.value = cname then match_pat env inner arg else No
  | PConstr (name, _), VConstr (cname, _) ->
      if name.value = cname then
        Problem (Error.make Error.Bad_constructor_arity pat.loc)
      else No
  | (PInt _ | PBool _ | PTuple _ | PConstr _), _ -> No

and match_pairs env pats items =
  match (pats, items) with
  | [], [] -> Yes env
  | pat :: pats, item :: items -> (
      match match_pat env pat item with
      | No -> No
      | Problem _ as problem -> problem
      | Yes env -> match_pairs env pats items)
  | _, _ -> No

let rec equal loc left right =
  match (left, right) with
  | VInt x, VInt y -> Ok (x = y)
  | VBool x, VBool y -> Ok (x = y)
  | VUnit, VUnit -> Ok true
  | VTuple xs, VTuple ys -> equal_list loc xs ys
  | VConstr (n1, None), VConstr (n2, None) -> Ok (n1 = n2)
  | VConstr (n1, Some x), VConstr (n2, Some y) ->
      if n1 = n2 then equal loc x y else Ok false
  | VConstr (n1, _), VConstr (n2, _) ->
      if n1 = n2 then fail Error.Bad_constructor_arity loc else Ok false
  | VFun _, _ | _, VFun _ | VPrim _, _ | _, VPrim _ ->
      fail Error.Bad_primitive loc
  | VInt _, _ | VBool _, _ | VUnit, _ | VTuple _, _ | VConstr _, _ ->
      fail Error.Bad_primitive loc

and equal_list loc xs ys =
  match (xs, ys) with
  | [], [] -> Ok true
  | x :: xs, y :: ys -> (
      match equal loc x y with
      | Error _ as err -> err
      | Ok false -> Ok false
      | Ok true -> equal_list loc xs ys)
  | _, _ -> fail Error.Bad_primitive loc

let div loc a b =
  if b = 0 then fail Error.Division_by_zero loc
  else
    try Ok (VInt (a / b))
    with Division_by_zero -> fail Error.Division_by_zero loc

let modulo loc a b =
  if b = 0 then fail Error.Division_by_zero loc
  else
    try Ok (VInt (a mod b))
    with Division_by_zero -> fail Error.Division_by_zero loc

let ints loc op a b =
  match op with
  | Add -> Ok (VInt (a + b))
  | Sub -> Ok (VInt (a - b))
  | Mul -> Ok (VInt (a * b))
  | Div -> div loc a b
  | Mod -> modulo loc a b
  | Or | And | Eq | Ne | Lt | Le | Gt | Ge -> fail Error.Bad_primitive loc

let order loc op a b =
  let answer =
    match op with
    | Lt -> a < b
    | Le -> a <= b
    | Gt -> a > b
    | Ge -> a >= b
    | Or | And | Eq | Ne | Add | Sub | Mul | Div | Mod -> false
  in
  match op with
  | Lt | Le | Gt | Ge -> Ok (VBool answer)
  | Or | And | Eq | Ne | Add | Sub | Mul | Div | Mod ->
      fail Error.Bad_primitive loc

let construct constrs name arg loc =
  match (find_constr constrs name, arg) with
  | None, _ -> Ok (VConstr (name, arg))
  | Some 0, None -> Ok (VConstr (name, None))
  | Some 0, Some _ | Some _, None -> fail Error.Bad_constructor_arity loc
  | Some 1, Some v -> Ok (VConstr (name, Some v))
  | Some n, Some (VTuple items) when List.length items = n ->
      Ok (VConstr (name, Some (VTuple items)))
  | Some _, Some _ -> fail Error.Bad_constructor_arity loc

let rhs (binding : binding) =
  match binding.params with
  | [] -> binding.body
  | params -> { loc = binding.loc; value = EFun (params, binding.body) }

let rec add_constructors constrs ctors =
  match ctors with
  | [] -> Ok constrs
  | ctor :: rest -> (
      let ctor : constructor = ctor in
      let name = ctor.name.value in
      match find_constr constrs name with
      | Some _ -> fail (Error.Duplicate_constructor name) ctor.loc
      | None -> add_constructors ((name, List.length ctor.args) :: constrs) rest
      )

let rec eval world expr =
  match expr.value with
  | EInt n -> Ok (VInt n)
  | EBool b -> Ok (VBool b)
  | EUnit -> Ok VUnit
  | EVar name -> lookup world.env name expr.loc
  | EFun (params, body) ->
      let names = List.map (fun param -> param.value) params in
      Ok (VFun (world.env, names, body))
  | ETuple exprs -> (
      match eval_list world exprs with
      | Error _ as err -> err
      | Ok vs -> Ok (VTuple vs))
  | EConstr (name, None) -> construct world.constrs name.value None expr.loc
  | EConstr (name, Some arg) -> (
      match eval world arg with
      | Error _ as err -> err
      | Ok v -> construct world.constrs name.value (Some v) expr.loc)
  | EUnop (_, arg) -> (
      match eval world arg with
      | Error _ as err -> err
      | Ok (VInt n) -> Ok (VInt (-n))
      | Ok _ -> fail Error.Bad_primitive expr.loc)
  | EBinop (left, op, right) -> binop world left op right
  | EIf (cond, yes, no) -> (
      match eval world cond with
      | Error _ as err -> err
      | Ok (VBool true) -> (eval [@tailcall]) world yes
      | Ok (VBool false) -> (eval [@tailcall]) world no
      | Ok _ -> fail Error.Bad_primitive cond.loc)
  | ELet (bindings, body) -> (
      match bind_lets world bindings with
      | Error _ as err -> err
      | Ok world -> (eval [@tailcall]) world body)
  | ELet_rec (bindings, body) -> (
      match bind_recs world bindings with
      | Error _ as err -> err
      | Ok world -> (eval [@tailcall]) world body)
  | EApp (func, arg) -> (
      match eval world func with
      | Error _ as err -> err
      | Ok func -> (
          match eval world arg with
          | Error _ as err -> err
          | Ok arg -> (apply [@tailcall]) world.constrs func arg expr.loc))
  | EMatch (scrut, arms) -> (
      match eval world scrut with
      | Error _ as err -> err
      | Ok v -> (choose [@tailcall]) world v arms expr.loc)

and eval_list world exprs =
  match exprs with
  | [] -> Ok []
  | expr :: rest -> (
      match eval world expr with
      | Error _ as err -> err
      | Ok v -> (
          match eval_list world rest with
          | Error _ as err -> err
          | Ok vs -> Ok (v :: vs)))

and binop world left op right =
  match op.value with
  | And -> (
      match eval world left with
      | Error _ as err -> err
      | Ok (VBool false) -> Ok (VBool false)
      | Ok (VBool true) -> bool_operand world right
      | Ok _ -> fail Error.Bad_primitive left.loc)
  | Or -> (
      match eval world left with
      | Error _ as err -> err
      | Ok (VBool true) -> Ok (VBool true)
      | Ok (VBool false) -> bool_operand world right
      | Ok _ -> fail Error.Bad_primitive left.loc)
  | Eq | Ne | Lt | Le | Gt | Ge | Add | Sub | Mul | Div | Mod -> (
      match eval world left with
      | Error _ as err -> err
      | Ok left -> (
          match eval world right with
          | Error _ as err -> err
          | Ok right -> operate op left right))

and bool_operand world expr =
  match eval world expr with
  | Error _ as err -> err
  | Ok (VBool b) -> Ok (VBool b)
  | Ok _ -> fail Error.Bad_primitive expr.loc

and operate op left right =
  match op.value with
  | And | Or -> fail Error.Bad_primitive op.loc
  | Eq -> (
      match equal op.loc left right with
      | Error _ as err -> err
      | Ok same -> Ok (VBool same))
  | Ne -> (
      match equal op.loc left right with
      | Error _ as err -> err
      | Ok same -> Ok (VBool (not same)))
  | Lt | Le | Gt | Ge -> (
      match (left, right) with
      | VInt a, VInt b -> order op.loc op.value a b
      | _ -> fail Error.Bad_primitive op.loc)
  | Add | Sub | Mul | Div | Mod -> (
      match (left, right) with
      | VInt a, VInt b -> ints op.loc op.value a b
      | _ -> fail Error.Bad_primitive op.loc)

and choose world v arms loc =
  match arms with
  | [] -> fail Error.Match_failure loc
  | arm :: rest -> (
      match check_pat [] arm.pattern with
      | Error _ as err -> err
      | Ok _ -> (
          match match_pat world.env arm.pattern v with
          | No -> (choose [@tailcall]) world v rest loc
          | Problem err -> Error err
          | Yes env -> (eval [@tailcall]) { world with env } arm.body))

and apply_prim prim arg loc =
  match (prim, arg) with
  | Print_int, VInt n ->
      write (string_of_int n);
      Ok VUnit
  | Print_bool, VBool true ->
      write "true";
      Ok VUnit
  | Print_bool, VBool false ->
      write "false";
      Ok VUnit
  | Print_int, _ | Print_bool, _ -> fail Error.Bad_primitive loc

and apply constrs func arg loc =
  match func with
  | VPrim prim -> apply_prim prim arg loc
  | VFun (env, params, body) -> (
      match params with
      | [] -> fail Error.Applied_non_function loc
      | [ name ] -> (eval [@tailcall]) { env = push env name arg; constrs } body
      | name :: rest -> Ok (VFun (push env name arg, rest, body)))
  | VInt _ | VBool _ | VUnit | VTuple _ | VConstr _ ->
      fail Error.Applied_non_function loc

and bind_lets world bindings =
  match eval_bindings world bindings with
  | Error _ as err -> err
  | Ok pairs ->
      let env =
        List.fold_left (fun env (name, v) -> push env name v) world.env pairs
      in
      Ok { world with env }

and eval_bindings world (bindings : binding list) =
  match bindings with
  | [] -> Ok []
  | binding :: rest -> (
      match eval world (rhs binding) with
      | Error _ as err -> err
      | Ok v -> (
          match eval_bindings world rest with
          | Error _ as err -> err
          | Ok pairs -> Ok ((binding.name.value, v) :: pairs)))

and bind_recs world (bindings : binding list) =
  let slots =
    List.map (fun (binding : binding) -> (binding, ref None)) bindings
  in
  let env =
    List.fold_left
      (fun env ((binding : binding), slot) -> (binding.name.value, slot) :: env)
      world.env slots
  in
  let world = { world with env } in
  let rec fill slots =
    match slots with
    | [] -> Ok world
    | (binding, slot) :: rest -> (
        match eval world (rhs binding) with
        | Error _ as err -> err
        | Ok v ->
            slot := Some v;
            fill rest)
  in
  fill slots

let rec eval_decls world acc decls =
  match decls with
  | [] -> Ok (world, List.rev acc)
  | decl :: rest -> (
      match decl.value with
      | DExpr expr -> (
          match eval world expr with
          | Error _ as err -> err
          | Ok v -> eval_decls world (v :: acc) rest)
      | DLet bindings -> (
          match bind_lets world bindings with
          | Error _ as err -> err
          | Ok world -> eval_decls world acc rest)
      | DLet_rec bindings -> (
          match bind_recs world bindings with
          | Error _ as err -> err
          | Ok world -> eval_decls world acc rest)
      | DType decl -> (
          match add_constructors world.constrs decl.constructors with
          | Error _ as err -> err
          | Ok constrs -> eval_decls { world with constrs } acc rest))

let origin =
  { file = ""; start_line = 1; start_col = 1; end_line = 1; end_col = 1 }

let expr (e : Syntax.expr) = Error.protect e.loc (fun () -> eval empty e)

let exec world (decls : Syntax.program) =
  let loc = match decls with decl :: _ -> decl.loc | [] -> origin in
  Error.protect loc (fun () -> eval_decls world [] decls)

let program decls =
  match exec empty decls with
  | Error _ as err -> err
  | Ok (_, values) -> Ok values
