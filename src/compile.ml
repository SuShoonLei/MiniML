(** Compile MiniML to bytecode (full surface language for the VM).

    Recursive closures: [Make_closure] with a placeholder free for [f], then
    [Set_free] patches that slot to the closure itself. *)

open Syntax
open Bytecode

let ( let* ) = Result.bind

type place = Local of int | Free of int
type builder = { mutable ops : (instr * location) list; mutable len : int }
type slots = { mutable next : int; mutable max : int }

type world = {
  mutable ctors : (string * int * int) list; (* name, tag, arity *)
  mutable next_tag : int;
  mutable fields : (string * (string * int)) list; (* field -> record, idx *)
  mutable records : (string * string list) list;
}

let unsupported loc msg =
  Error.make (Error.Unexpected_failure ("bytecode: " ^ msg)) loc

let builder () = { ops = []; len = 0 }
let empty_world () = { ctors = []; next_tag = 0; fields = []; records = [] }

let emit b loc instr =
  b.ops <- (instr, loc) :: b.ops;
  b.len <- b.len + 1

let pc b = b.len

let patch b index instr =
  let rev_i = b.len - 1 - index in
  let rec go i acc = function
    | [] -> List.rev acc
    | (_old, loc) :: rest when i = 0 ->
        List.rev_append acc ((instr, loc) :: rest)
    | x :: rest -> go (i - 1) (x :: acc) rest
  in
  b.ops <- go rev_i [] b.ops

let finalize b main_locals =
  let items = List.rev b.ops in
  {
    code = Array.of_list (List.map fst items);
    locs = Array.of_list (List.map snd items);
    main_locals;
  }

let lookup env name =
  let rec go = function
    | [] -> None
    | (n, p) :: _ when n = name -> Some p
    | _ :: rest -> go rest
  in
  go env

let rec mem_name name = function
  | [] -> false
  | n :: _ when n = name -> true
  | _ :: rest -> mem_name name rest

let uniq names =
  let rec go seen = function
    | [] -> List.rev seen
    | n :: rest -> if mem_name n seen then go seen rest else go (n :: seen) rest
  in
  go [] names

let find_ctor world name =
  let rec go = function
    | [] -> None
    | (n, tag, arity) :: _ when n = name -> Some (tag, arity)
    | _ :: rest -> go rest
  in
  go world.ctors

let add_ctor world name arity =
  match find_ctor world name with
  | Some (tag, _) -> tag
  | None ->
      let tag = world.next_tag in
      world.next_tag <- tag + 1;
      world.ctors <- (name, tag, arity) :: world.ctors;
      tag

let find_field world name =
  let rec go = function
    | [] -> None
    | (n, info) :: _ when n = name -> Some info
    | _ :: rest -> go rest
  in
  go world.fields

let rec free_in bound expr =
  match expr.value with
  | EInt _ | EBool _ | EUnit -> []
  | EVar name -> if mem_name name bound then [] else [ name ]
  | EFun (params, body) ->
      let bound =
        List.fold_left (fun b (p : ident) -> p.value :: b) bound params
      in
      free_in bound body
  | EApp (f, a) -> free_in bound f @ free_in bound a
  | ELet (bindings, body) ->
      let from_rhs =
        List.concat_map
          (fun (bind : binding) ->
            let params = List.map (fun (p : ident) -> p.value) bind.params in
            free_in (params @ bound) bind.body)
          bindings
      in
      let bound =
        List.fold_left
          (fun b (bind : binding) -> bind.name.value :: b)
          bound bindings
      in
      from_rhs @ free_in bound body
  | ELet_rec (bindings, body) ->
      let bound =
        List.fold_left
          (fun b (bind : binding) -> bind.name.value :: b)
          bound bindings
      in
      let from_rhs =
        List.concat_map
          (fun (bind : binding) ->
            let params = List.map (fun (p : ident) -> p.value) bind.params in
            free_in (params @ bound) bind.body)
          bindings
      in
      from_rhs @ free_in bound body
  | EIf (c, t, e) -> free_in bound c @ free_in bound t @ free_in bound e
  | EBinop (l, _, r) -> free_in bound l @ free_in bound r
  | EUnop (_, a) -> free_in bound a
  | ETuple es -> List.concat_map (free_in bound) es
  | ESeq (a, c) -> free_in bound a @ free_in bound c
  | EConstr (_, Some a) -> free_in bound a
  | EConstr (_, None) -> []
  | EMatch (s, arms) ->
      free_in bound s
      @ List.concat_map (fun (arm : arm) -> free_in bound arm.body) arms
  | ERecord fields ->
      List.concat_map (fun (f : field_bind) -> free_in bound f.expr) fields
  | EField (e, _) -> free_in bound e
  | EUpdate (e, fields) ->
      free_in bound e
      @ List.concat_map (fun (f : field_bind) -> free_in bound f.expr) fields

let free_vars params env expr =
  let bound = List.map (fun (p : ident) -> p.value) params in
  let names = uniq (free_in bound expr) in
  List.filter
    (fun n -> match lookup env n with Some _ -> true | None -> false)
    names

let fresh_local slots =
  let i = slots.next in
  slots.next <- i + 1;
  if slots.next > slots.max then slots.max <- slots.next;
  i

let rec compile_expr b world env slots ~tail expr =
  match expr.value with
  | EInt n ->
      emit b expr.loc (Const_int n);
      Ok ()
  | EBool v ->
      emit b expr.loc (Const_bool v);
      Ok ()
  | EUnit ->
      emit b expr.loc Const_unit;
      Ok ()
  | EVar name -> (
      match lookup env name with
      | Some (Local i) ->
          emit b expr.loc (Load i);
          Ok ()
      | Some (Free i) ->
          emit b expr.loc (Load_free i);
          Ok ()
      | None ->
          Error
            (Error.make
               (Error.Unbound { sort = Value; name; suggestion = None })
               expr.loc))
  | EUnop (op, arg) -> (
      match op.value with
      | Neg ->
          let* () = compile_expr b world env slots ~tail:false arg in
          emit b op.loc Neg;
          Ok ()
      | Deref ->
          let* () = compile_expr b world env slots ~tail:false arg in
          emit b op.loc Deref;
          Ok ())
  | EBinop (left, op, right) ->
      compile_binop b world env slots ~tail expr.loc left op right
  | EIf (cond, thn, els) ->
      let loc = expr.loc in
      let* () = compile_expr b world env slots ~tail:false cond in
      let else_hole = pc b in
      emit b loc (Jump_if_false 0);
      let* () = compile_expr b world env slots ~tail thn in
      let end_hole = pc b in
      emit b loc (Jump 0);
      let else_pc = pc b in
      patch b else_hole (Jump_if_false (else_pc - else_hole - 1));
      let* () = compile_expr b world env slots ~tail els in
      let after = pc b in
      patch b end_hole (Jump (after - end_hole - 1));
      Ok ()
  | ESeq (a, c) ->
      let* () = compile_expr b world env slots ~tail:false a in
      emit b a.loc Pop;
      compile_expr b world env slots ~tail c
  | EApp (fn, arg) ->
      let* () = compile_expr b world env slots ~tail:false fn in
      let* () = compile_expr b world env slots ~tail:false arg in
      emit b expr.loc (if tail then Tail_call else Call);
      Ok ()
  | EFun (params, body) -> compile_fun b world env slots expr.loc params body
  | ELet (bindings, body) ->
      compile_lets b world env slots ~tail ~rec_:false bindings body
  | ELet_rec (bindings, body) ->
      compile_lets b world env slots ~tail ~rec_:true bindings body
  | ETuple es ->
      let* () =
        List.fold_left
          (fun acc e ->
            match acc with
            | Error _ as err -> err
            | Ok () -> compile_expr b world env slots ~tail:false e)
          (Ok ()) es
      in
      emit b expr.loc (Make_tuple (List.length es));
      Ok ()
  | EConstr (name, None) ->
      let tag = add_ctor world name.value 0 in
      emit b expr.loc (Make_constr { tag; name = name.value; arity = 0 });
      Ok ()
  | EConstr (name, Some arg) ->
      let arity =
        match find_ctor world name.value with Some (_, a) -> a | None -> 1
      in
      let tag = add_ctor world name.value (max 1 arity) in
      let* () = compile_expr b world env slots ~tail:false arg in
      emit b expr.loc (Make_constr { tag; name = name.value; arity = 1 });
      Ok ()
  | EMatch (scrut, arms) ->
      compile_match b world env slots ~tail scrut arms expr.loc
  | ERecord fields -> compile_record b world env slots expr.loc fields
  | EField (e, name) -> (
      match find_field world name.value with
      | None ->
          Error
            (Error.make
               (Error.Unbound
                  { sort = Field; name = name.value; suggestion = None })
               name.loc)
      | Some (_record, idx) ->
          let* () = compile_expr b world env slots ~tail:false e in
          emit b name.loc (Get_field idx);
          Ok ())
  | EUpdate (base, fields) ->
      compile_update b world env slots expr.loc base fields

and compile_binop b world env slots ~tail loc left op right =
  match op.value with
  | And ->
      let* () = compile_expr b world env slots ~tail:false left in
      let hole = pc b in
      emit b loc (Jump_if_false 0);
      let* () = compile_expr b world env slots ~tail right in
      let end_hole = pc b in
      emit b loc (Jump 0);
      let false_pc = pc b in
      patch b hole (Jump_if_false (false_pc - hole - 1));
      emit b loc (Const_bool false);
      let after = pc b in
      patch b end_hole (Jump (after - end_hole - 1));
      Ok ()
  | Or ->
      let* () = compile_expr b world env slots ~tail:false left in
      let hole = pc b in
      emit b loc (Jump_if_false 0);
      emit b loc (Const_bool true);
      let end_hole = pc b in
      emit b loc (Jump 0);
      let right_pc = pc b in
      patch b hole (Jump_if_false (right_pc - hole - 1));
      let* () = compile_expr b world env slots ~tail right in
      let after = pc b in
      patch b end_hole (Jump (after - end_hole - 1));
      Ok ()
  | Assign ->
      let* () = compile_expr b world env slots ~tail:false left in
      let* () = compile_expr b world env slots ~tail:false right in
      emit b op.loc Assign;
      Ok ()
  | Eq | Ne | Lt | Le | Gt | Ge | Add | Sub | Mul | Div | Mod ->
      let* () = compile_expr b world env slots ~tail:false left in
      let* () = compile_expr b world env slots ~tail:false right in
      let instr =
        match op.value with
        | Add -> Add
        | Sub -> Sub
        | Mul -> Mul
        | Div -> Div
        | Mod -> Mod
        | Eq -> Eq
        | Ne -> Ne
        | Lt -> Lt
        | Le -> Le
        | Gt -> Gt
        | Ge -> Ge
        | And | Or | Assign -> Add
      in
      emit b op.loc instr;
      Ok ()

and push_var b env loc name =
  match lookup env name with
  | Some (Local i) ->
      emit b loc (Load i);
      Ok ()
  | Some (Free i) ->
      emit b loc (Load_free i);
      Ok ()
  | None ->
      Error
        (Error.make
           (Error.Unbound { sort = Value; name; suggestion = None })
           loc)

and emit_function_body b world loc params body frees =
  let entry_hole = pc b in
  emit b loc (Make_closure { entry = 0; frees = List.length frees; locals = 0 });
  let skip_hole = pc b in
  emit b loc (Jump 0);
  let entry = pc b in
  let free_env = List.mapi (fun i name -> (name, Free i)) frees in
  let param_slots =
    List.mapi (fun i (p : ident) -> (p.value, Local i)) params
  in
  let fun_slots = { next = List.length params; max = List.length params } in
  let fun_env = param_slots @ free_env in
  let* () = compile_expr b world fun_env fun_slots ~tail:true body in
  emit b loc Return;
  let after = pc b in
  patch b skip_hole (Jump (after - skip_hole - 1));
  patch b entry_hole
    (Make_closure { entry; frees = List.length frees; locals = fun_slots.max });
  Ok ()

and compile_fun b world env slots loc params body =
  match params with
  | [] -> Error (unsupported loc "fun without parameters")
  | [ param ] ->
      let frees = free_vars [ param ] env body in
      let* () =
        List.fold_left
          (fun acc name ->
            match acc with
            | Error _ as e -> e
            | Ok () -> push_var b env loc name)
          (Ok ()) frees
      in
      emit_function_body b world loc [ param ] body frees
  | param :: rest ->
      let inner = { loc; value = EFun (rest, body) } in
      compile_fun b world env slots loc [ param ] inner

and nest_params loc params body =
  List.fold_right
    (fun (p : ident) body -> { loc; value = EFun ([ p ], body) })
    params body

and compile_lets b world env slots ~tail ~rec_ bindings body =
  if not rec_ then
    let rec go env = function
      | [] -> compile_expr b world env slots ~tail body
      | (bind : binding) :: rest ->
          let* () =
            match bind.params with
            | [] -> compile_expr b world env slots ~tail:false bind.body
            | params -> compile_fun b world env slots bind.loc params bind.body
          in
          let slot = fresh_local slots in
          emit b bind.loc (Store slot);
          go ((bind.name.value, Local slot) :: env) rest
    in
    go env bindings
  else compile_let_rec b world env slots ~tail bindings body

and compile_let_rec b world env slots ~tail bindings body =
  (* Mutual [let rec]: build every closure with placeholders for sibling
     frees, store them all, then [Set_free] once every slot is defined. *)
  let reserved =
    List.map
      (fun (bind : binding) ->
        let slot = fresh_local slots in
        (bind, slot))
      bindings
  in
  let rec_env =
    List.fold_left
      (fun e ((bind : binding), slot) -> (bind.name.value, Local slot) :: e)
      env reserved
  in
  let rec_names =
    List.map (fun ((bind : binding), _) -> bind.name.value) reserved
  in
  let slot_of name =
    let rec go = function
      | [] -> None
      | ((bind : binding), slot) :: _ when bind.name.value = name -> Some slot
      | _ :: rest -> go rest
    in
    go reserved
  in
  let free_lists : (binding * int * string list) list ref = ref [] in
  let* () =
    List.fold_left
      (fun acc ((bind : binding), slot) ->
        match acc with
        | Error _ as e -> e
        | Ok () -> (
            match bind.params with
            | [] -> Error (unsupported bind.loc "let rec of a non-function")
            | params -> (
                let nested = nest_params bind.loc params bind.body in
                match nested.value with
                | EFun (ps, bdy) ->
                    let frees = free_vars ps rec_env nested in
                    free_lists := (bind, slot, frees) :: !free_lists;
                    let* () =
                      List.fold_left
                        (fun acc name ->
                          match acc with
                          | Error _ as e -> e
                          | Ok () ->
                              if mem_name name rec_names then (
                                emit b bind.loc Const_unit;
                                Ok ())
                              else push_var b env bind.loc name)
                        (Ok ()) frees
                    in
                    let* () =
                      emit_function_body b world bind.loc ps bdy frees
                    in
                    emit b bind.loc (Store slot);
                    Ok ()
                | _ -> Error (unsupported bind.loc "let rec of a non-function"))
            ))
      (Ok ()) reserved
  in
  let* () =
    List.fold_left
      (fun acc ((bind : binding), slot, frees) ->
        match acc with
        | Error _ as e -> e
        | Ok () ->
            (* [Set_free] leaves the closure on the stack, so every patch is
               followed by its own [Pop]. A function that mentions two or more
               names of its group would otherwise leak a closure per extra
               name. *)
            let* () =
              List.fold_left
                (fun (acc, fi) name ->
                  match acc with
                  | Error _ as e -> (e, fi + 1)
                  | Ok () ->
                      if mem_name name rec_names then (
                        emit b bind.loc (Load slot);
                        (match slot_of name with
                        | Some src -> emit b bind.loc (Load src)
                        | None -> ());
                        emit b bind.loc (Set_free fi);
                        emit b bind.loc Pop;
                        (Ok (), fi + 1))
                      else (Ok (), fi + 1))
                (Ok (), 0) frees
              |> fst
            in
            Ok ())
      (Ok ()) (List.rev !free_lists)
  in
  compile_expr b world rec_env slots ~tail body

and compile_pattern b world env slots scrut_slot (pat : pattern) fail_holes =
  let loc = pat.loc in
  match (pat.value : pattern_desc) with
  | PWildcard -> Ok env
  | PVar name ->
      emit b loc (Load scrut_slot);
      let slot = fresh_local slots in
      emit b loc (Store slot);
      Ok ((name, Local slot) :: env)
  | PInt n ->
      emit b loc (Load scrut_slot);
      emit b loc (Const_int n);
      emit b loc Eq;
      let hole = pc b in
      emit b loc (Jump_if_false 0);
      fail_holes := hole :: !fail_holes;
      Ok env
  | PBool v ->
      emit b loc (Load scrut_slot);
      emit b loc (Const_bool v);
      emit b loc Eq;
      let hole = pc b in
      emit b loc (Jump_if_false 0);
      fail_holes := hole :: !fail_holes;
      Ok env
  | PTuple pats ->
      let rec go env i = function
        | [] -> Ok env
        | p :: rest ->
            emit b loc (Load scrut_slot);
            emit b loc (Get_field i);
            let tmp = fresh_local slots in
            emit b loc (Store tmp);
            let* env = compile_pattern b world env slots tmp p fail_holes in
            go env (i + 1) rest
      in
      go env 0 pats
  | PConstr (name, None) ->
      let tag =
        match find_ctor world name.value with
        | Some (t, _) -> t
        | None -> add_ctor world name.value 0
      in
      emit b loc (Load scrut_slot);
      emit b loc (Is_constr tag);
      let hole = pc b in
      emit b loc (Jump_if_false 0);
      fail_holes := hole :: !fail_holes;
      Ok env
  | PConstr (name, Some inner) ->
      let tag =
        match find_ctor world name.value with
        | Some (t, _) -> t
        | None -> add_ctor world name.value 1
      in
      emit b loc (Load scrut_slot);
      emit b loc (Is_constr tag);
      let hole = pc b in
      emit b loc (Jump_if_false 0);
      fail_holes := hole :: !fail_holes;
      emit b loc (Load scrut_slot);
      emit b loc Constr_arg;
      let tmp = fresh_local slots in
      emit b loc (Store tmp);
      compile_pattern b world env slots tmp inner fail_holes

and arm_ctor_tag world (arm : arm) =
  match arm.pattern.value with
  | PConstr (name, _) -> (
      match find_ctor world name.value with
      | Some (tag, _) -> Some tag
      | None -> Some (add_ctor world name.value 0))
  | PWildcard | PVar _ -> None
  | _ -> None

and irrefutable_pat (pat : pattern) =
  (* Bindings that cannot fail; nested constructors/literals can fail and must
     fall through to later arms, so they are not safe under Switch_constr. *)
  match pat.value with
  | PWildcard | PVar _ -> true
  | PTuple ps -> List.for_all irrefutable_pat ps
  | PConstr _ | PInt _ | PBool _ -> false

and all_ctor_or_default arms =
  let rec go saw_default = function
    | [] -> true
    | (arm : arm) :: rest -> (
        match arm.pattern.value with
        | PConstr (_, None) -> (not saw_default) && go false rest
        | PConstr (_, Some inner) ->
            (not saw_default) && irrefutable_pat inner && go false rest
        | PWildcard | PVar _ -> go true rest
        | _ -> false)
  in
  go false arms

and all_int_lit arms =
  List.for_all
    (fun (arm : arm) ->
      match arm.pattern.value with
      | PInt _ | PWildcard | PVar _ -> true
      | _ -> false)
    arms

and all_bool_lit arms =
  List.for_all
    (fun (arm : arm) ->
      match arm.pattern.value with
      | PBool _ | PWildcard | PVar _ -> true
      | _ -> false)
    arms

and compile_match_sequential b world env slots ~tail scrut_slot arms loc =
  let end_holes = ref [] in
  let rec go = function
    | [] ->
        emit b loc Match_fail;
        Ok ()
    | (arm : arm) :: rest ->
        let fail_holes = ref [] in
        let* arm_env =
          compile_pattern b world env slots scrut_slot arm.pattern fail_holes
        in
        let* () = compile_expr b world arm_env slots ~tail arm.body in
        let end_hole = pc b in
        emit b loc (Jump 0);
        end_holes := end_hole :: !end_holes;
        let next = pc b in
        List.iter
          (fun h -> patch b h (Jump_if_false (next - h - 1)))
          !fail_holes;
        go rest
  in
  let* () = go arms in
  let after = pc b in
  List.iter (fun h -> patch b h (Jump (after - h - 1))) !end_holes;
  Ok ()

and compile_match_switch_constr b world env slots ~tail scrut_slot arms loc =
  emit b loc (Load scrut_slot);
  let switch_pc = pc b in
  emit b loc (Switch_constr { cases = []; default_off = 0 });
  let end_holes = ref [] in
  let cases = ref [] in
  let default_pc = ref None in
  let fail_holes_to_match = ref [] in
  let emit_arm (arm : arm) =
    emit b loc Pop;
    let fail_holes = ref [] in
    let* arm_env =
      compile_pattern b world env slots scrut_slot arm.pattern fail_holes
    in
    let* () = compile_expr b world arm_env slots ~tail arm.body in
    let end_hole = pc b in
    emit b loc (Jump 0);
    end_holes := end_hole :: !end_holes;
    List.iter
      (fun h -> fail_holes_to_match := h :: !fail_holes_to_match)
      !fail_holes;
    Ok ()
  in
  let rec go = function
    | [] -> Ok ()
    | (arm : arm) :: rest -> (
        match arm_ctor_tag world arm with
        | Some tag ->
            cases := (tag, pc b) :: !cases;
            let* () = emit_arm arm in
            go rest
        | None ->
            default_pc := Some (pc b);
            let* () = emit_arm arm in
            Ok ())
  in
  let* () = go arms in
  (match !default_pc with
  | Some _ -> ()
  | None ->
      default_pc := Some (pc b);
      emit b loc Pop;
      emit b loc Match_fail);
  let fail_pc = pc b in
  if !fail_holes_to_match <> [] then emit b loc Match_fail;
  List.iter
    (fun h -> patch b h (Jump_if_false (fail_pc - h - 1)))
    !fail_holes_to_match;
  let after = pc b in
  List.iter (fun h -> patch b h (Jump (after - h - 1))) !end_holes;
  let def = match !default_pc with Some p -> p | None -> after in
  let case_offs =
    List.rev_map (fun (tag, p) -> (tag, p - switch_pc - 1)) !cases
  in
  patch b switch_pc
    (Switch_constr { cases = case_offs; default_off = def - switch_pc - 1 });
  Ok ()

and compile_match_switch_int b world env slots ~tail scrut_slot arms loc =
  emit b loc (Load scrut_slot);
  let switch_pc = pc b in
  emit b loc (Switch_int { cases = []; default_off = 0 });
  let end_holes = ref [] in
  let cases = ref [] in
  let default_pc = ref None in
  let rec go = function
    | [] -> (
        match !default_pc with
        | Some _ -> Ok ()
        | None ->
            default_pc := Some (pc b);
            emit b loc Pop;
            emit b loc Match_fail;
            Ok ())
    | (arm : arm) :: rest -> (
        match arm.pattern.value with
        | PInt n ->
            cases := (n, pc b) :: !cases;
            emit b loc Pop;
            let* () = compile_expr b world env slots ~tail arm.body in
            let end_hole = pc b in
            emit b loc (Jump 0);
            end_holes := end_hole :: !end_holes;
            go rest
        | PWildcard | PVar _ ->
            default_pc := Some (pc b);
            emit b loc Pop;
            let fail_holes = ref [] in
            let* arm_env =
              compile_pattern b world env slots scrut_slot arm.pattern
                fail_holes
            in
            let* () = compile_expr b world arm_env slots ~tail arm.body in
            let end_hole = pc b in
            emit b loc (Jump 0);
            end_holes := end_hole :: !end_holes;
            Ok ()
        | _ -> go rest)
  in
  let* () = go arms in
  let after = pc b in
  List.iter (fun h -> patch b h (Jump (after - h - 1))) !end_holes;
  let def = match !default_pc with Some p -> p | None -> after in
  let case_offs = List.rev_map (fun (n, p) -> (n, p - switch_pc - 1)) !cases in
  patch b switch_pc
    (Switch_int { cases = case_offs; default_off = def - switch_pc - 1 });
  Ok ()

and compile_match_switch_bool b world env slots ~tail scrut_slot arms loc =
  let true_arm = ref None in
  let false_arm = ref None in
  let default_arm = ref None in
  List.iter
    (fun (arm : arm) ->
      match arm.pattern.value with
      | PBool true when !true_arm = None -> true_arm := Some arm
      | PBool false when !false_arm = None -> false_arm := Some arm
      | (PWildcard | PVar _) when !default_arm = None -> default_arm := Some arm
      | _ -> ())
    arms;
  emit b loc (Load scrut_slot);
  let switch_pc = pc b in
  emit b loc (Switch_bool { true_off = 0; false_off = 0 });
  let end_holes = ref [] in
  let emit_body (arm : arm) =
    emit b loc Pop;
    let fail_holes = ref [] in
    let* arm_env =
      compile_pattern b world env slots scrut_slot arm.pattern fail_holes
    in
    let* () = compile_expr b world arm_env slots ~tail arm.body in
    let end_hole = pc b in
    emit b loc (Jump 0);
    end_holes := end_hole :: !end_holes;
    Ok ()
  in
  let emit_fail () =
    emit b loc Pop;
    emit b loc Match_fail;
    Ok ()
  in
  let true_pc = pc b in
  let* () =
    match (!true_arm, !default_arm) with
    | Some arm, _ -> emit_body arm
    | None, Some arm -> emit_body arm
    | None, None -> emit_fail ()
  in
  let false_pc = pc b in
  let* () =
    match (!false_arm, !default_arm) with
    | Some arm, _ -> emit_body arm
    | None, Some arm -> emit_body arm
    | None, None -> emit_fail ()
  in
  let after = pc b in
  List.iter (fun h -> patch b h (Jump (after - h - 1))) !end_holes;
  patch b switch_pc
    (Switch_bool
       {
         true_off = true_pc - switch_pc - 1;
         false_off = false_pc - switch_pc - 1;
       });
  Ok ()

and compile_match b world env slots ~tail scrut arms loc =
  let* () = compile_expr b world env slots ~tail:false scrut in
  let scrut_slot = fresh_local slots in
  emit b loc (Store scrut_slot);
  if arms <> [] && all_ctor_or_default arms then
    compile_match_switch_constr b world env slots ~tail scrut_slot arms loc
  else if arms <> [] && all_int_lit arms then
    compile_match_switch_int b world env slots ~tail scrut_slot arms loc
  else if arms <> [] && all_bool_lit arms then
    compile_match_switch_bool b world env slots ~tail scrut_slot arms loc
  else compile_match_sequential b world env slots ~tail scrut_slot arms loc

and compile_record b world env slots loc fields =
  (* Determine record type from first field. *)
  match fields with
  | [] -> Error (unsupported loc "empty record")
  | first :: _ -> (
      match find_field world first.name.value with
      | None ->
          Error
            (Error.make
               (Error.Unbound
                  { sort = Field; name = first.name.value; suggestion = None })
               first.name.loc)
      | Some (record_name, _) -> (
          match List.assoc_opt record_name world.records with
          | None -> Error (unsupported loc ("unknown record " ^ record_name))
          | Some order ->
              let* () =
                List.fold_left
                  (fun acc fname ->
                    match acc with
                    | Error _ as e -> e
                    | Ok () -> (
                        match
                          List.find_opt
                            (fun (f : field_bind) -> f.name.value = fname)
                            fields
                        with
                        | None ->
                            Error (Error.make (Error.Missing_field fname) loc)
                        | Some bind ->
                            compile_expr b world env slots ~tail:false bind.expr
                        ))
                  (Ok ()) order
              in
              emit b loc (Make_record (Array.of_list order));
              Ok ()))

and compile_update b world env slots loc base fields =
  let* () = compile_expr b world env slots ~tail:false base in
  let base_slot = fresh_local slots in
  emit b loc (Store base_slot);
  match fields with
  | [] ->
      emit b loc (Load base_slot);
      Ok ()
  | first :: _ -> (
      match find_field world first.name.value with
      | None ->
          Error
            (Error.make
               (Error.Unbound
                  { sort = Field; name = first.name.value; suggestion = None })
               first.name.loc)
      | Some (record_name, _) -> (
          match List.assoc_opt record_name world.records with
          | None -> Error (unsupported loc ("unknown record " ^ record_name))
          | Some order ->
              let* () =
                List.fold_left
                  (fun acc fname ->
                    match acc with
                    | Error _ as e -> e
                    | Ok () -> (
                        match
                          List.find_opt
                            (fun (f : field_bind) -> f.name.value = fname)
                            fields
                        with
                        | Some bind ->
                            compile_expr b world env slots ~tail:false bind.expr
                        | None ->
                            emit b loc (Load base_slot);
                            (match find_field world fname with
                            | Some (_, idx) -> emit b loc (Get_field idx)
                            | None -> ());
                            Ok ()))
                  (Ok ()) order
              in
              emit b loc (Make_record (Array.of_list order));
              Ok ()))

let register_type world (decl : type_decl) =
  match decl.body with
  | Variant ctors ->
      List.iter
        (fun (c : constructor) ->
          ignore (add_ctor world c.name.value (List.length c.args)))
        ctors;
      Ok ()
  | Record fields ->
      let names = List.map (fun (f : field_decl) -> f.name.value) fields in
      world.records <- (decl.name.value, names) :: world.records;
      List.iteri
        (fun i (f : field_decl) ->
          world.fields <- (f.name.value, (decl.name.value, i)) :: world.fields)
        fields;
      Ok ()

(** Locals: 0=print_int, 1=print_bool, 2=ref *)
let initial_env =
  [ ("print_int", Local 0); ("print_bool", Local 1); ("ref", Local 2) ]

let compile_decl b world env slots = function
  | DType decls ->
      let* () =
        List.fold_left
          (fun acc d ->
            match acc with Error _ as e -> e | Ok () -> register_type world d)
          (Ok ()) decls
      in
      Ok env
  | DLet bindings ->
      let rec go env = function
        | [] -> Ok env
        | (bind : binding) :: rest ->
            let* () =
              match bind.params with
              | [] -> compile_expr b world env slots ~tail:false bind.body
              | params ->
                  compile_fun b world env slots bind.loc params bind.body
            in
            let slot = fresh_local slots in
            emit b bind.loc (Store slot);
            go ((bind.name.value, Local slot) :: env) rest
      in
      go env bindings
  | DLet_rec bindings ->
      let unit_loc =
        match bindings with
        | b :: _ -> b.loc
        | [] ->
            {
              file = "";
              start_line = 1;
              start_col = 1;
              end_line = 1;
              end_col = 1;
            }
      in
      let unit = { loc = unit_loc; value = EUnit } in
      let before = slots.next in
      let* () = compile_let_rec b world env slots ~tail:false bindings unit in
      emit b unit_loc Pop;
      let rec_env =
        List.mapi
          (fun i (bind : binding) -> (bind.name.value, Local (before + i)))
          bindings
        @ env
      in
      Ok rec_env
  | DExpr e ->
      let* () = compile_expr b world env slots ~tail:false e in
      Ok env

let program (decls : program) =
  let b = builder () in
  let world = empty_world () in
  let slots = { next = 3; max = 3 } in
  let rec go env = function
    | [] ->
        emit b
          {
            file = "";
            start_line = 1;
            start_col = 1;
            end_line = 1;
            end_col = 1;
          }
          Halt;
        Ok (finalize b slots.max)
    | decl :: rest ->
        let* env = compile_decl b world env slots decl.value in
        go env rest
  in
  go initial_env decls
