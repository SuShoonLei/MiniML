(** Syntax → Core → Syntax. *)

open Syntax

type world = {
  mutable ctors : (string * int) list;
  mutable next_tag : int;
  mutable fields : (string * int) list;
  mutable records : (string * string list) list;
}

let empty_world () = { ctors = []; next_tag = 0; fields = []; records = [] }

let find_ctor w name =
  let rec go = function
    | [] -> None
    | (n, t) :: _ when n = name -> Some t
    | _ :: rest -> go rest
  in
  go w.ctors

let add_ctor w name =
  match find_ctor w name with
  | Some t -> t
  | None ->
      let t = w.next_tag in
      w.next_tag <- t + 1;
      w.ctors <- (name, t) :: w.ctors;
      t

let find_field w name =
  let rec go = function
    | [] -> None
    | (n, i) :: _ when n = name -> Some i
    | _ :: rest -> go rest
  in
  go w.fields

let record_order w field_name =
  let rec go = function
    | [] -> None
    | (_, names) :: rest ->
        if List.exists (fun n -> n = field_name) names then Some names
        else go rest
  in
  go w.records

let register_type w (decl : type_decl) =
  match decl.body with
  | Variant ctors ->
      List.iter
        (fun (c : constructor) -> ignore (add_ctor w c.name.value))
        ctors
  | Record fields ->
      let names = List.map (fun (f : field_decl) -> f.name.value) fields in
      w.records <- (decl.name.value, names) :: w.records;
      List.iteri
        (fun i (f : field_decl) -> w.fields <- (f.name.value, i) :: w.fields)
        fields

let lookup env name =
  let rec go = function
    | [] -> None
    | (n, id) :: _ when n = name -> Some id
    | _ :: rest -> go rest
  in
  go env

let bind_name env name =
  let id = Core.fresh name in
  (id, (name, id) :: env)

let at loc node : Core.expr = { loc; node }

let rec lower_pat w env (pat : pattern) =
  match pat.value with
  | PWildcard -> (Core.PWild, env)
  | PVar name ->
      let id, env = bind_name env name in
      (Core.PVar id, env)
  | PInt n -> (Core.PInt n, env)
  | PBool b -> (Core.PBool b, env)
  | PTuple ps ->
      let rec go env acc = function
        | [] -> (Core.PTuple (List.rev acc), env)
        | p :: rest ->
            let p', env = lower_pat w env p in
            go env (p' :: acc) rest
      in
      go env [] ps
  | PConstr (name, None) ->
      let tag = add_ctor w name.value in
      (Core.PConstr (name.value, tag, None), env)
  | PConstr (name, Some inner) ->
      let tag = add_ctor w name.value in
      let inner', env = lower_pat w env inner in
      (Core.PConstr (name.value, tag, Some inner'), env)

let binop_prim = function
  | Eq -> Core.Eq
  | Ne -> Core.Ne
  | Lt -> Core.Lt
  | Le -> Core.Le
  | Gt -> Core.Gt
  | Ge -> Core.Ge
  | Add -> Core.Add
  | Sub -> Core.Sub
  | Mul -> Core.Mul
  | Div -> Core.Div
  | Mod -> Core.Mod
  | Assign -> Core.Assign
  | And | Or -> Core.Add

let rec lower_expr w env (e : expr) =
  let loc = e.loc in
  match e.value with
  | EInt n -> at loc (Core.Lit_int n)
  | EBool b -> at loc (Core.Lit_bool b)
  | EUnit -> at loc Core.Lit_unit
  | EVar name -> (
      match lookup env name with
      | Some id -> at loc (Core.Var id)
      | None -> at loc (Core.Var (Core.fresh name)))
  | EFun (params, body) ->
      let rec nest env = function
        | [] -> lower_expr w env body
        | (p : ident) :: rest ->
            let id, env = bind_name env p.value in
            at loc (Core.Fun (id, nest env rest))
      in
      nest env params
  | EApp (f, a) -> at loc (Core.App (lower_expr w env f, lower_expr w env a))
  | ELet (bindings, body) -> lower_lets w env loc bindings body
  | ELet_rec (bindings, body) -> lower_let_rec w env loc bindings body
  | EIf (c, t, f) ->
      at loc
        (Core.If (lower_expr w env c, lower_expr w env t, lower_expr w env f))
  | EBinop (left, op, right) -> (
      match op.value with
      | And ->
          at loc
            (Core.If
               ( lower_expr w env left,
                 lower_expr w env right,
                 at op.loc (Core.Lit_bool false) ))
      | Or ->
          at loc
            (Core.If
               ( lower_expr w env left,
                 at op.loc (Core.Lit_bool true),
                 lower_expr w env right ))
      | _ ->
          (* Keep the operator span so div/mod zero errors match Eval. *)
          at op.loc
            (Core.Prim
               ( binop_prim op.value,
                 [ lower_expr w env left; lower_expr w env right ] )))
  | EUnop (op, arg) -> (
      match op.value with
      | Neg -> at op.loc (Core.Prim (Core.Neg, [ lower_expr w env arg ]))
      | Deref -> at op.loc (Core.Prim (Core.Deref, [ lower_expr w env arg ])))
  | ETuple es -> at loc (Core.Tuple (List.map (lower_expr w env) es))
  | EConstr (name, None) ->
      let tag = add_ctor w name.value in
      at loc (Core.Constr (name.value, tag, []))
  | EConstr (name, Some arg) ->
      let tag = add_ctor w name.value in
      at loc (Core.Constr (name.value, tag, [ lower_expr w env arg ]))
  | EMatch (scrut, arms) ->
      let scrut' = lower_expr w env scrut in
      let arms' =
        List.map
          (fun (arm : arm) ->
            let pat, env' = lower_pat w env arm.pattern in
            (pat, lower_expr w env' arm.body))
          arms
      in
      at loc (Core.Match (scrut', arms'))
  | ERecord fields -> lower_record w env loc fields
  | EField (base, name) ->
      let idx = match find_field w name.value with Some i -> i | None -> 0 in
      at loc (Core.Proj (lower_expr w env base, idx, name.value))
  | EUpdate (base, fields) -> lower_update w env loc base fields
  | ESeq (a, b) -> at loc (Core.Seq (lower_expr w env a, lower_expr w env b))

and lower_lets w env loc bindings body =
  match bindings with
  | [] -> lower_expr w env body
  | (b : binding) :: rest ->
      let rhs =
        match b.params with
        | [] -> lower_expr w env b.body
        | params ->
            lower_expr w env { loc = b.loc; value = EFun (params, b.body) }
      in
      let id, env' = bind_name env b.name.value in
      at loc (Core.Let (id, rhs, lower_lets w env' loc rest body))

and lower_let_rec w env loc bindings body =
  let reserved =
    List.map
      (fun (b : binding) ->
        let id = Core.fresh b.name.value in
        (b, id))
      bindings
  in
  let env' =
    List.fold_left
      (fun e ((b : binding), id) -> (b.name.value, id) :: e)
      env reserved
  in
  let binds =
    List.map
      (fun ((b : binding), id) ->
        let rhs =
          match b.params with
          | [] -> lower_expr w env' b.body
          | params ->
              lower_expr w env' { loc = b.loc; value = EFun (params, b.body) }
        in
        (id, rhs))
      reserved
  in
  at loc (Core.Let_rec (binds, lower_expr w env' body))

and lower_record w env loc (fields : field_bind list) =
  match fields with
  | [] -> at loc (Core.Record ([||], []))
  | (first : field_bind) :: _ -> (
      match record_order w first.name.value with
      | Some order ->
          let es =
            List.map
              (fun fname ->
                match
                  List.find_opt
                    (fun (f : field_bind) -> f.name.value = fname)
                    fields
                with
                | Some f -> lower_expr w env f.expr
                | None -> at loc Core.Lit_unit)
              order
          in
          at loc (Core.Record (Array.of_list order, es))
      | None ->
          let names =
            Array.of_list
              (List.map (fun (f : field_bind) -> f.name.value) fields)
          in
          let es =
            List.map (fun (f : field_bind) -> lower_expr w env f.expr) fields
          in
          at loc (Core.Record (names, es)))

and lower_update w env loc base (fields : field_bind list) =
  let base' = lower_expr w env base in
  match fields with
  | [] -> base'
  | (first : field_bind) :: _ -> (
      match record_order w first.name.value with
      | None -> base'
      | Some order ->
          let es =
            List.mapi
              (fun i fname ->
                match
                  List.find_opt
                    (fun (f : field_bind) -> f.name.value = fname)
                    fields
                with
                | Some f -> lower_expr w env f.expr
                | None -> at loc (Core.Proj (base', i, fname)))
              order
          in
          at loc (Core.Record (Array.of_list order, es)))

let make_builtins () =
  List.map
    (fun name ->
      let id = Core.fresh name in
      (name, id))
    [ "print_int"; "print_bool"; "ref" ]

let lower_top_let w env (b : binding) =
  let rhs =
    match b.params with
    | [] -> lower_expr w env b.body
    | params -> lower_expr w env { loc = b.loc; value = EFun (params, b.body) }
  in
  let id, env' = bind_name env b.name.value in
  (id, rhs, env')

let lower_decl w env (decl : decl) =
  match decl.value with
  | DType decls ->
      List.iter (register_type w) decls;
      ([ Core.Type decls ], env)
  | DLet bindings ->
      let rec go env acc = function
        | [] -> (List.rev acc, env)
        | (b : binding) :: rest ->
            let id, rhs, env' = lower_top_let w env b in
            go env' (Core.Let (id, rhs) :: acc) rest
      in
      go env [] bindings
  | DLet_rec bindings ->
      let reserved =
        List.map
          (fun (b : binding) ->
            let id = Core.fresh b.name.value in
            (b, id))
          bindings
      in
      let env' =
        List.fold_left
          (fun e ((b : binding), id) -> (b.name.value, id) :: e)
          env reserved
      in
      let binds =
        List.map
          (fun ((b : binding), id) ->
            let rhs =
              match b.params with
              | [] -> lower_expr w env' b.body
              | params ->
                  lower_expr w env'
                    { loc = b.loc; value = EFun (params, b.body) }
            in
            (id, rhs))
          reserved
      in
      ([ Core.Let_rec binds ], env')
  | DExpr e -> ([ Core.Expr (lower_expr w env e) ], env)

let program (decls : program) =
  Core.reset_uids ();
  let w = empty_world () in
  let env = make_builtins () in
  let rec go env acc = function
    | [] -> List.rev acc
    | decl :: rest ->
        let items, env = lower_decl w env decl in
        go env (List.rev_append items acc) rest
  in
  go env [] decls

(* ——— lift ——— *)

let is_builtin = function
  | "print_int" | "print_bool" | "ref" -> true
  | _ -> false

let syn_var_name (id : Core.id) =
  if is_builtin id.name then id.name else Printf.sprintf "%s$%d" id.name id.uid

let syn_id (id : Core.id) : ident =
  let loc =
    { file = ""; start_line = 1; start_col = 1; end_line = 1; end_col = 1 }
  in
  { loc; value = syn_var_name id }

let syn_name loc name : ident = { loc; value = name }

let dummy_loc =
  { file = ""; start_line = 1; start_col = 1; end_line = 1; end_col = 1 }

let rec lift_pat (p : Core.pattern) : pattern =
  let loc = dummy_loc in
  match p with
  | Core.PWild -> { loc; value = PWildcard }
  | Core.PVar id -> { loc; value = PVar (syn_var_name id) }
  | Core.PInt n -> { loc; value = PInt n }
  | Core.PBool b -> { loc; value = PBool b }
  | Core.PTuple ps -> { loc; value = PTuple (List.map lift_pat ps) }
  | Core.PConstr (name, _, None) ->
      { loc; value = PConstr (syn_name loc name, None) }
  | Core.PConstr (name, _, Some inner) ->
      { loc; value = PConstr (syn_name loc name, Some (lift_pat inner)) }

let prim_binop = function
  | Core.Add -> Add
  | Core.Sub -> Sub
  | Core.Mul -> Mul
  | Core.Div -> Div
  | Core.Mod -> Mod
  | Core.Eq -> Eq
  | Core.Ne -> Ne
  | Core.Lt -> Lt
  | Core.Le -> Le
  | Core.Gt -> Gt
  | Core.Ge -> Ge
  | Core.Assign -> Assign
  | Core.Neg | Core.Ref | Core.Deref -> Add

let rec unwrap_funs params (e : Core.expr) =
  match e.node with
  | Core.Fun (p, body) -> unwrap_funs (params @ [ syn_id p ]) body
  | _ -> (params, e)

let rec lift_expr (e : Core.expr) : expr =
  let loc = e.loc in
  let v desc = { loc; value = desc } in
  match e.node with
  | Core.Lit_int n -> v (EInt n)
  | Core.Lit_bool b -> v (EBool b)
  | Core.Lit_unit -> v EUnit
  | Core.Var id -> v (EVar (syn_var_name id))
  | Core.Fun (x, body) ->
      let params, body = unwrap_funs [ syn_id x ] body in
      v (EFun (params, lift_expr body))
  | Core.App (f, a) -> v (EApp (lift_expr f, lift_expr a))
  | Core.Let (x, rhs, body) ->
      let params, rhs_body = unwrap_funs [] rhs in
      let bind : binding =
        { loc = rhs.loc; name = syn_id x; params; body = lift_expr rhs_body }
      in
      v (ELet ([ bind ], lift_expr body))
  | Core.Let_rec (binds, body) ->
      let bindings : binding list =
        List.map
          (fun (x, rhs) ->
            let params, rhs_body = unwrap_funs [] rhs in
            ({
               loc = rhs.loc;
               name = syn_id x;
               params;
               body = lift_expr rhs_body;
             }
              : binding))
          binds
      in
      v (ELet_rec (bindings, lift_expr body))
  | Core.If (c, t, f) -> v (EIf (lift_expr c, lift_expr t, lift_expr f))
  | Core.Tuple es -> v (ETuple (List.map lift_expr es))
  | Core.Constr (name, _, []) -> v (EConstr (syn_name loc name, None))
  | Core.Constr (name, _, [ arg ]) ->
      v (EConstr (syn_name loc name, Some (lift_expr arg)))
  | Core.Constr (name, _, args) ->
      v
        (EConstr (syn_name loc name, Some (v (ETuple (List.map lift_expr args)))))
  | Core.Proj (base, _i, name) -> v (EField (lift_expr base, syn_name loc name))
  | Core.Prim (Core.Neg, [ a ]) -> v (EUnop ({ loc; value = Neg }, lift_expr a))
  | Core.Prim (Core.Deref, [ a ]) ->
      v (EUnop ({ loc; value = Deref }, lift_expr a))
  | Core.Prim (Core.Ref, [ a ]) -> v (EApp (v (EVar "ref"), lift_expr a))
  | Core.Prim (p, [ a; b ]) ->
      v (EBinop (lift_expr a, { loc; value = prim_binop p }, lift_expr b))
  | Core.Prim (_, args) -> (
      match args with [] -> v EUnit | a :: _ -> lift_expr a)
  | Core.Seq (a, b) -> v (ESeq (lift_expr a, lift_expr b))
  | Core.Match (s, arms) ->
      let arms : arm list =
        List.map
          (fun (p, b) ->
            ({ loc; pattern = lift_pat p; body = lift_expr b } : arm))
          arms
      in
      v (EMatch (lift_expr s, arms))
  | Core.Record (names, es) ->
      let fields : field_bind list =
        List.mapi
          (fun i e ->
            let n =
              if i < Array.length names then names.(i)
              else "f" ^ string_of_int i
            in
            ({ loc; name = syn_name loc n; expr = lift_expr e } : field_bind))
          es
      in
      v (ERecord fields)

let lift_item = function
  | Core.Type decls ->
      let loc = match decls with d :: _ -> d.loc | [] -> dummy_loc in
      { loc; value = DType decls }
  | Core.Let (x, e) ->
      let params, body = unwrap_funs [] e in
      let bind : binding =
        { loc = e.loc; name = syn_id x; params; body = lift_expr body }
      in
      { loc = e.loc; value = DLet [ bind ] }
  | Core.Let_rec binds ->
      let loc = match binds with (_, e) :: _ -> e.loc | [] -> dummy_loc in
      let bindings : binding list =
        List.map
          (fun (x, e) ->
            let params, body = unwrap_funs [] e in
            ({ loc = e.loc; name = syn_id x; params; body = lift_expr body }
              : binding))
          binds
      in
      { loc; value = DLet_rec bindings }
  | Core.Expr e -> { loc = e.loc; value = DExpr (lift_expr e) }

let to_syntax (items : Core.program) = List.map lift_item items
