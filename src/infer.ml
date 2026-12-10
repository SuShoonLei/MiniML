(** Hindley-Milner inference. [let] generalizes; a lambda parameter does not.
    [Oracle] scans the environment. [Levels] uses [enter_level] and
    [leave_level]. *)

open Syntax

type mode = Oracle | Levels

type scheme = {
  params : string list;
  args : type_expr list;
  result_name : string;
}

type poly = { quant : int list; body : Types.t }
(** A type scheme. [quant] lists the generic variable ids. Empty means the
    binding is monomorphic and every use shares [body]. *)

type record_scheme = {
  params : string list;
  name : string;
  fields : (string * type_expr) list;
}
(** A record type: parameters, the type name, and fields in declaration order.
*)

type field_scheme = { record : record_scheme }
(** One globally unique field and the record it belongs to. *)

type ctx = {
  gen : Types.gen;
  mode : mode;
  mutable types : (string * int) list;
  mutable ctors : (string * scheme) list;
  mutable fields : (string * field_scheme) list;
  mutable warnings : Error.warning list;
  mutable type_decls : type_decl list;
  mutable type_spans : (location * string) list option;
      (** When [Some], each inferred expression (and binding name) records
          [loc, Types.show ty]. [None] means hover collection is off. *)
}

type binding_view = { name : string; ty : string }
(** One visible value binding and its type. *)

let note_type ctx loc ty =
  match ctx.type_spans with
  | None -> ()
  | Some spans -> ctx.type_spans <- Some ((loc, Types.show ty) :: spans)

let ( let* ) = Result.bind

let rec lookup name = function
  | [] -> None
  | (found, value) :: rest ->
      if found = name then Some value else lookup name rest

let rec keys = function [] -> [] | (name, _) :: rest -> name :: keys rest

(** Insertions, deletions, and substitutions. Used only to suggest a name. *)
let distance a b =
  let n = String.length a in
  let m = String.length b in
  let row = Array.make (m + 1) 0 in
  for j = 0 to m do
    row.(j) <- j
  done;
  for i = 1 to n do
    let diagonal = ref (i - 1) in
    row.(0) <- i;
    for j = 1 to m do
      let saved = row.(j) in
      let cost = if a.[i - 1] = b.[j - 1] then 0 else 1 in
      let deletion = row.(j) + 1 in
      let insertion = row.(j - 1) + 1 in
      let substitution = !diagonal + cost in
      let best = if deletion < insertion then deletion else insertion in
      let best = if substitution < best then substitution else best in
      row.(j) <- best;
      diagonal := saved
    done
  done;
  row.(m)

let suggest name candidates =
  let rec search candidates best =
    match candidates with
    | [] -> best
    | candidate :: rest ->
        let score = distance name candidate in
        let best =
          if score = 0 || score > 2 then best
          else
            match best with
            | None -> Some (candidate, score)
            | Some (chosen, chosen_score) ->
                if
                  score < chosen_score
                  || (score = chosen_score && candidate < chosen)
                then Some (candidate, score)
                else best
        in
        search rest best
  in
  match search candidates None with
  | None -> None
  | Some (candidate, _) -> Some candidate

let unbound sort name candidates loc =
  Result.Error
    (Error.make
       (Error.Unbound { sort; name; suggestion = suggest name candidates })
       loc)

let mismatch loc actual expected =
  let actual, expected = Types.show_pair actual expected in
  Result.Error (Error.make (Error.Type_mismatch { actual; expected }) loc)

let unify_at loc actual expected =
  match Unify.unify actual expected with
  | Ok () -> Result.Ok ()
  | Error Unify.Infinite -> Result.Error (Error.make Error.Infinite_type loc)
  | Error (Unify.Mismatch (actual, expected)) -> mismatch loc actual expected

let mono ty = { quant = []; body = ty }

let rec mem_id id = function
  | [] -> false
  | found :: rest -> found = id || mem_id id rest

let add_id id acc = if mem_id id acc then acc else id :: acc

(** Free variable ids in [ty], after following links. *)
let rec free_ids ty acc =
  match Types.repr ty with
  | Var v -> add_id v.id acc
  | Int | Bool | Unit -> acc
  | Arrow (left, right) -> free_ids right (free_ids left acc)
  | Tuple tys -> List.fold_left (fun acc ty -> free_ids ty acc) acc tys
  | Constr (tys, _) -> List.fold_left (fun acc ty -> free_ids ty acc) acc tys

(** The oracle. A variable free in [ty] is generic exactly when no binding
    already in [env] mentions it. Quantified variables of those bindings do not
    count: each use has its own copy. *)
let generalize_oracle env ty =
  let rec escaped = function
    | [] -> []
    | (_, scheme) :: rest ->
        let free =
          List.filter
            (fun id -> not (mem_id id scheme.quant))
            (free_ids scheme.body [])
        in
        List.fold_left (fun acc id -> add_id id acc) (escaped rest) free
  in
  let quant =
    List.filter (fun id -> not (mem_id id (escaped env))) (free_ids ty [])
  in
  { quant; body = ty }

(** Free variables born inside the current [let]. [leave_level] has already run,
    so the surrounding level is [limit]. *)
let rec generic_ids limit ty acc =
  match Types.repr ty with
  | Var v -> if v.level > limit then add_id v.id acc else acc
  | Int | Bool | Unit -> acc
  | Arrow (left, right) -> generic_ids limit right (generic_ids limit left acc)
  | Tuple tys -> List.fold_left (fun acc ty -> generic_ids limit ty acc) acc tys
  | Constr (tys, _) ->
      List.fold_left (fun acc ty -> generic_ids limit ty acc) acc tys

let generalize_levels ctx ty =
  { quant = generic_ids (Types.level ctx.gen) ty []; body = ty }

let generalize ctx env ty =
  match ctx.mode with
  | Oracle -> generalize_oracle env ty
  | Levels -> generalize_levels ctx ty

(** Copy [ty], replacing each generic variable with one fresh variable.
    Variables that are not generic stay the same cell. *)
let instantiate_poly ctx scheme =
  match scheme.quant with
  | [] -> scheme.body
  | quant ->
      let table = Hashtbl.create (List.length quant) in
      let rec fresh_for = function
        | [] -> ()
        | id :: rest ->
            Hashtbl.add table id (Types.fresh ctx.gen);
            fresh_for rest
      in
      fresh_for quant;
      let rec copy ty =
        match Types.repr ty with
        | Var v -> (
            match Hashtbl.find_opt table v.id with
            | Some fresh -> fresh
            | None -> ty)
        | Int -> Types.Int
        | Bool -> Types.Bool
        | Unit -> Types.Unit
        | Arrow (left, right) -> Types.Arrow (copy left, copy right)
        | Tuple tys -> Types.Tuple (List.map copy tys)
        | Constr (tys, name) -> Types.Constr (List.map copy tys, name)
      in
      copy scheme.body

let enter_level ctx = Types.enter_level ctx.gen
let leave_level ctx = Types.leave_level ctx.gen

(** Run [body] one level deeper in [Levels] mode. The oracle ignores levels, so
    it leaves the generator where it is. *)
let under_let ctx body =
  (match ctx.mode with Levels -> enter_level ctx | Oracle -> ());
  let result = body () in
  (match ctx.mode with Levels -> leave_level ctx | Oracle -> ());
  result

let extend env pairs =
  List.fold_left (fun env (name, scheme) -> (name, scheme) :: env) env pairs

(** A syntactic value for the value restriction: literals, variables, [fun], and
    constructor / tuple / record forms whose parts are values. [let f x = e]
    counts as a value because it is a function. *)
let rec is_value expr =
  match expr.value with
  | EInt _ | EBool _ | EUnit | EVar _ | EFun _ -> true
  | EConstr (_, None) -> true
  | EConstr (_, Some arg) -> is_value arg
  | ETuple items -> List.for_all is_value items
  | ERecord fields ->
      List.for_all (fun (f : field_bind) -> is_value f.expr) fields
  | EUnop (op, arg) -> (
      match op.value with Neg -> is_value arg | Deref -> false)
  | EApp _ | ELet _ | ELet_rec _ | EIf _ | EBinop _ | EMatch _ | EField _
  | EUpdate _ | ESeq _ ->
      false

let binding_is_value (binding : binding) =
  match binding.params with _ :: _ -> true | [] -> is_value binding.body

let schemes_of ctx env pairs =
  List.map
    (fun (name, ty) ->
      let scheme = generalize ctx env ty in
      (name, scheme))
    pairs

let note_rec_bindings ctx (bindings : binding list) pairs =
  let rec loop bindings pairs =
    match (bindings, pairs) with
    | [], [] -> ()
    | (binding : binding) :: bindings, (_name, scheme) :: pairs ->
        note_type ctx binding.name.loc scheme.body;
        loop bindings pairs
    | _, _ -> ()
  in
  loop bindings pairs

let schemes_of_bindings ctx env (bindings : binding list) pairs =
  let rec loop bindings pairs =
    match (bindings, pairs) with
    | [], [] -> []
    | (binding : binding) :: bindings, (name, ty) :: pairs ->
        let scheme =
          if binding_is_value binding then generalize ctx env ty
          else (
            Types.mark_weak_at (Types.level ctx.gen) ty;
            Unify.lower (Types.level ctx.gen) ty;
            mono ty)
        in
        note_type ctx binding.name.loc scheme.body;
        (name, scheme) :: loop bindings pairs
    | _, _ -> []
  in
  loop bindings pairs

let bind_params ctx env params =
  let rec loop env acc = function
    | [] -> (env, List.rev acc)
    | (param : ident) :: rest ->
        let ty = Types.fresh ctx.gen in
        loop ((param.value, mono ty) :: env) (ty :: acc) rest
  in
  loop env [] params

let rec arrow_of args body =
  match args with
  | [] -> body
  | arg :: rest -> Types.Arrow (arg, arrow_of rest body)

let rec translate ctx subst ty =
  match ty.value with
  | TInt -> Result.Ok Types.Int
  | TBool -> Result.Ok Types.Bool
  | TUnit -> Result.Ok Types.Unit
  | TVar name -> (
      match lookup name subst with
      | Some found -> Result.Ok found
      | None ->
          let candidates = List.map (fun (param, _) -> "'" ^ param) subst in
          unbound Error.Type_name ("'" ^ name) candidates ty.loc)
  | TArrow (left, right) ->
      let* left = translate ctx subst left in
      let* right = translate ctx subst right in
      Result.Ok (Types.Arrow (left, right))
  | TTuple tys ->
      let* tys = translate_list ctx subst tys in
      Result.Ok (Types.Tuple tys)
  | TConstr (args, name) -> (
      let* args = translate_list ctx subst args in
      match lookup name.value ctx.types with
      | None -> unbound Error.Type_name name.value (keys ctx.types) name.loc
      | Some expected when expected = List.length args ->
          Result.Ok (Types.Constr (args, name.value))
      | Some expected ->
          Result.Error
            (Error.make
               (Error.Bad_type_arity
                  { name = name.value; expected; actual = List.length args })
               ty.loc))

and translate_list ctx subst = function
  | [] -> Result.Ok []
  | ty :: rest ->
      let* ty = translate ctx subst ty in
      let* rest = translate_list ctx subst rest in
      Result.Ok (ty :: rest)

let instantiate ctx (scheme : scheme) =
  let subst =
    List.map (fun name -> (name, Types.fresh ctx.gen)) scheme.params
  in
  let* arg =
    match scheme.args with
    | [] -> Result.Ok None
    | [ ty ] ->
        let* ty = translate ctx subst ty in
        Result.Ok (Some ty)
    | tys ->
        let* tys = translate_list ctx subst tys in
        Result.Ok (Some (Types.Tuple tys))
  in
  let result_args = List.map (fun (_, ty) -> ty) subst in
  Result.Ok (arg, Types.Constr (result_args, scheme.result_name))

let lookup_ctor ctx (name : ident) =
  match lookup name.value ctx.ctors with
  | None -> unbound Error.Constructor name.value (keys ctx.ctors) name.loc
  | Some scheme -> instantiate ctx scheme

let rec bind_pat ctx env bound pat scrut =
  match pat.value with
  | PWildcard -> Result.Ok (env, bound)
  | PVar name ->
      if List.exists (fun found -> found = name) bound then
        Result.Error (Error.make (Error.Duplicate_binding name) pat.loc)
      else Result.Ok ((name, mono scrut) :: env, name :: bound)
  | PInt _ ->
      let* () = unify_at pat.loc scrut Types.Int in
      Result.Ok (env, bound)
  | PBool _ ->
      let* () = unify_at pat.loc scrut Types.Bool in
      Result.Ok (env, bound)
  | PTuple pats ->
      let pairs = fresh_pairs ctx.gen pats in
      let* () = unify_at pat.loc scrut (Types.Tuple (component_types pairs)) in
      bind_pairs ctx env bound pairs
  | PConstr (name, arg) -> (
      let* arg_ty, result = lookup_ctor ctx name in
      let* () = unify_at pat.loc result scrut in
      match (arg, arg_ty) with
      | None, None -> Result.Ok (env, bound)
      | Some inner, Some expected -> bind_pat ctx env bound inner expected
      | None, Some expected ->
          mismatch pat.loc result (Types.Arrow (expected, result))
      | Some inner, None ->
          let arg_ty = Types.fresh ctx.gen in
          let* _ = bind_pat ctx env bound inner arg_ty in
          mismatch pat.loc (Types.Arrow (arg_ty, result)) result)

and fresh_pairs gen = function
  | [] -> []
  | pat :: rest -> (pat, Types.fresh gen) :: fresh_pairs gen rest

and component_types = function
  | [] -> []
  | (_, ty) :: rest -> ty :: component_types rest

and bind_pairs ctx env bound = function
  | [] -> Result.Ok (env, bound)
  | (pat, ty) :: rest ->
      let* env, bound = bind_pat ctx env bound pat ty in
      bind_pairs ctx env bound rest

let lookup_field ctx (name : ident) =
  match lookup name.value ctx.fields with
  | None -> unbound Error.Field name.value (keys ctx.fields) name.loc
  | Some info -> Result.Ok info

let instantiate_record ctx (record : record_scheme) =
  let subst =
    List.map (fun name -> (name, Types.fresh ctx.gen)) record.params
  in
  let result_args = List.map (fun (_, ty) -> ty) subst in
  let record_ty = Types.Constr (result_args, record.name) in
  let rec field_types = function
    | [] -> Result.Ok []
    | (fname, fty) :: rest ->
        let* ty = translate ctx subst fty in
        let* rest = field_types rest in
        Result.Ok ((fname, ty) :: rest)
  in
  let* field_tys = field_types record.fields in
  Result.Ok (record_ty, field_tys)

let find_provided name binds =
  let rec search = function
    | [] -> None
    | (bind : field_bind) :: rest ->
        if bind.name.value = name then Some bind else search rest
  in
  search binds

let rec ensure_unique seen = function
  | [] -> Result.Ok ()
  | (bind : field_bind) :: rest ->
      if List.exists (fun n -> n = bind.name.value) seen then
        Result.Error
          (Error.make (Error.Duplicate_field bind.name.value) bind.name.loc)
      else ensure_unique (bind.name.value :: seen) rest

let rec infer ctx env expr =
  let* ty =
    match expr.value with
    | EInt _ -> Result.Ok Types.Int
    | EBool _ -> Result.Ok Types.Bool
    | EUnit -> Result.Ok Types.Unit
    | EVar name -> (
        match lookup name env with
        | Some scheme -> Result.Ok (instantiate_poly ctx scheme)
        | None -> unbound Error.Value name (keys env) expr.loc)
    | EFun (params, body) ->
        let env, args = bind_params ctx env params in
        let* body = infer ctx env body in
        Result.Ok (arrow_of args body)
    | EApp (func, arg) -> infer_app ctx env func arg
    | ELet (bindings, body) ->
        let* env = bind_let ctx env bindings in
        infer ctx env body
    | ELet_rec (bindings, body) ->
        let* env = bind_let_rec ctx env bindings in
        infer ctx env body
    | EIf (cond, then_, else_) ->
        let* cond_ty = infer ctx env cond in
        let* () = unify_at cond.loc cond_ty Types.Bool in
        let* then_ty = infer ctx env then_ in
        let* else_ty = infer ctx env else_ in
        let* () = unify_at else_.loc else_ty then_ty in
        Result.Ok then_ty
    | EBinop (left, op, right) -> infer_binop ctx env left op right
    | EUnop (op, arg) -> infer_unop ctx env op arg
    | ETuple items ->
        let* tys = infer_list ctx env items in
        Result.Ok (Types.Tuple tys)
    | EConstr (name, arg) -> infer_constr ctx env expr.loc name arg
    | EMatch (scrut, arms) -> infer_match ctx env expr.loc scrut arms
    | ERecord fields -> infer_record ctx env expr.loc fields
    | EField (e, name) -> infer_field ctx env e name
    | EUpdate (e, fields) -> infer_update ctx env e fields
    | ESeq (left, right) -> infer_seq ctx env left right
  in
  note_type ctx expr.loc ty;
  Result.Ok ty

and infer_list ctx env = function
  | [] -> Result.Ok []
  | expr :: rest ->
      let* ty = infer ctx env expr in
      let* rest = infer_list ctx env rest in
      Result.Ok (ty :: rest)

and infer_app ctx env func arg =
  let* func_ty = infer ctx env func in
  let* arg_ty = infer ctx env arg in
  let domain = Types.fresh ctx.gen in
  let result = Types.fresh ctx.gen in
  let* () = unify_at func.loc func_ty (Types.Arrow (domain, result)) in
  let* () = unify_at arg.loc arg_ty domain in
  Result.Ok result

and infer_binop ctx env left op right =
  match op.value with
  | Add | Sub | Mul | Div | Mod ->
      infer_ground ctx env left right Types.Int Types.Int
  | Lt | Le | Gt | Ge -> infer_ground ctx env left right Types.Int Types.Bool
  | And | Or -> infer_ground ctx env left right Types.Bool Types.Bool
  | Eq | Ne ->
      let* left_ty = infer ctx env left in
      let* right_ty = infer ctx env right in
      let* () = unify_at right.loc right_ty left_ty in
      Result.Ok Types.Bool
  | Assign ->
      let* left_ty = infer ctx env left in
      let* right_ty = infer ctx env right in
      let cell = Types.fresh ctx.gen in
      let* () = unify_at left.loc left_ty (Types.Constr ([ cell ], "ref")) in
      let* () = unify_at right.loc right_ty cell in
      Result.Ok Types.Unit

and infer_unop ctx env op arg =
  match op.value with
  | Neg ->
      let* ty = infer ctx env arg in
      let* () = unify_at arg.loc ty Types.Int in
      Result.Ok Types.Int
  | Deref ->
      let* ty = infer ctx env arg in
      let cell = Types.fresh ctx.gen in
      let* () = unify_at arg.loc ty (Types.Constr ([ cell ], "ref")) in
      Result.Ok cell

and infer_seq ctx env left right =
  let* left_ty = infer ctx env left in
  (match Types.repr left_ty with
  | Unit -> ()
  | _ ->
      ctx.warnings <-
        ctx.warnings
        @ [ { Error.loc = left.loc; issue = Error.Non_unit_sequence } ]);
  infer ctx env right

and infer_ground ctx env left right operand result =
  let* left_ty = infer ctx env left in
  let* () = unify_at left.loc left_ty operand in
  let* right_ty = infer ctx env right in
  let* () = unify_at right.loc right_ty operand in
  Result.Ok result

and infer_constr ctx env loc name arg =
  let* arg_ty, result = lookup_ctor ctx name in
  match (arg, arg_ty) with
  | None, None -> Result.Ok result
  | Some expr, Some expected ->
      let* actual = infer ctx env expr in
      let* () = unify_at expr.loc actual expected in
      Result.Ok result
  | None, Some expected -> mismatch loc result (Types.Arrow (expected, result))
  | Some expr, None ->
      let* actual = infer ctx env expr in
      mismatch expr.loc (Types.Arrow (actual, result)) result

and infer_record ctx env loc fields =
  match fields with
  | [] ->
      Result.Error
        (Error.make
           (Error.Unbound { sort = Error.Field; name = ""; suggestion = None })
           loc)
  | first :: _ ->
      let* () = ensure_unique [] fields in
      let* info = lookup_field ctx first.name in
      let record = info.record in
      let rec check_owners = function
        | [] -> Result.Ok ()
        | (bind : field_bind) :: rest -> (
            match lookup bind.name.value ctx.fields with
            | None ->
                unbound Error.Field bind.name.value (keys ctx.fields)
                  bind.name.loc
            | Some other when other.record.name = record.name ->
                check_owners rest
            | Some _ ->
                Result.Error
                  (Error.make
                     (Error.Foreign_field
                        { field = bind.name.value; record = record.name })
                     bind.name.loc))
      in
      let* () = check_owners fields in
      let* record_ty, field_tys = instantiate_record ctx record in
      let rec check_required = function
        | [] -> Result.Ok ()
        | (fname, expected) :: rest -> (
            match find_provided fname fields with
            | None -> Result.Error (Error.make (Error.Missing_field fname) loc)
            | Some bind ->
                let* actual = infer ctx env bind.expr in
                let* () = unify_at bind.expr.loc actual expected in
                check_required rest)
      in
      let* () = check_required field_tys in
      Result.Ok record_ty

and infer_field ctx env e (name : ident) =
  let* info = lookup_field ctx name in
  let* record_ty, field_tys = instantiate_record ctx info.record in
  let* e_ty = infer ctx env e in
  let* () = unify_at e.loc e_ty record_ty in
  match List.assoc_opt name.value field_tys with
  | Some ty -> Result.Ok ty
  | None -> unbound Error.Field name.value (keys ctx.fields) name.loc

and infer_update ctx env base fields =
  let* () = ensure_unique [] fields in
  let* base_ty = infer ctx env base in
  match fields with
  | [] -> Result.Ok base_ty
  | first :: _ ->
      let* info = lookup_field ctx first.name in
      let record = info.record in
      let expected_name =
        match Types.repr base_ty with
        | Constr (_, name) -> name
        | _ -> record.name
      in
      let rec check_owners = function
        | [] -> Result.Ok ()
        | (bind : field_bind) :: rest -> (
            match lookup bind.name.value ctx.fields with
            | None ->
                unbound Error.Field bind.name.value (keys ctx.fields)
                  bind.name.loc
            | Some other when other.record.name = expected_name ->
                check_owners rest
            | Some _ ->
                Result.Error
                  (Error.make
                     (Error.Foreign_field
                        { field = bind.name.value; record = expected_name })
                     bind.name.loc))
      in
      let* () = check_owners fields in
      let* record_ty, field_tys = instantiate_record ctx record in
      let* () = unify_at base.loc base_ty record_ty in
      let rec check_updates = function
        | [] -> Result.Ok ()
        | (bind : field_bind) :: rest -> (
            match List.assoc_opt bind.name.value field_tys with
            | None ->
                unbound Error.Field bind.name.value (keys ctx.fields)
                  bind.name.loc
            | Some expected ->
                let* actual = infer ctx env bind.expr in
                let* () = unify_at bind.expr.loc actual expected in
                check_updates rest)
      in
      let* () = check_updates fields in
      Result.Ok record_ty

and raw_ctors ctors =
  let rec rev acc = function
    | [] -> acc
    | (name, scheme) :: rest ->
        rev
          ({
             Exhaustive.type_name = scheme.result_name;
             params = scheme.params;
             name;
             args = scheme.args;
           }
          :: acc)
          rest
  in
  rev [] ctors

and infer_match ctx env loc scrut arms =
  let* scrut_ty = infer ctx env scrut in
  let result = Types.fresh ctx.gen in
  let* () = infer_arms ctx env scrut_ty result arms in
  let found = Exhaustive.warnings (raw_ctors ctx.ctors) scrut_ty loc arms in
  ctx.warnings <- ctx.warnings @ found;
  Result.Ok result

and infer_arms ctx env scrut_ty result = function
  | [] -> Result.Ok ()
  | arm :: rest ->
      let* arm_env, _bound = bind_pat ctx env [] arm.pattern scrut_ty in
      let* body = infer ctx arm_env arm.body in
      let* () = unify_at arm.body.loc body result in
      infer_arms ctx env scrut_ty result rest

and infer_rhs ctx env (binding : binding) =
  let env, args = bind_params ctx env binding.params in
  let* body = infer ctx env binding.body in
  Result.Ok (arrow_of args body)

and infer_bindings ctx env = function
  | [] -> Result.Ok []
  | (binding : binding) :: rest ->
      let* ty = infer_rhs ctx env binding in
      let* rest = infer_bindings ctx env rest in
      Result.Ok ((binding.name.value, ty) :: rest)

and bind_let ctx env bindings =
  let* pairs = under_let ctx (fun () -> infer_bindings ctx env bindings) in
  Result.Ok (extend env (schemes_of_bindings ctx env bindings pairs))

and bind_let_rec ctx env bindings =
  let* pairs =
    under_let ctx (fun () ->
        let env_inner, pending = place_rec ctx env bindings in
        let* typed = check_rec ctx env_inner pending in
        Result.Ok typed)
  in
  (* [let rec] of a function stays generalized; the value restriction does not
     apply. *)
  let schemes = schemes_of ctx env pairs in
  note_rec_bindings ctx bindings schemes;
  Result.Ok (extend env schemes)

and place_rec ctx env bindings =
  let rec loop env acc = function
    | [] -> (env, List.rev acc)
    | (binding : binding) :: rest ->
        let placeholder = Types.fresh ctx.gen in
        loop
          ((binding.name.value, mono placeholder) :: env)
          ((binding, placeholder) :: acc)
          rest
  in
  loop env [] bindings

and check_rec ctx env = function
  | [] -> Result.Ok []
  | ((binding : binding), placeholder) :: rest ->
      let* ty = infer_rhs ctx env binding in
      let* () = unify_at binding.loc ty placeholder in
      let* rest = check_rec ctx env rest in
      Result.Ok ((binding.name.value, ty) :: rest)

let check_constructors ctx result_name params constructors =
  let subst = List.map (fun name -> (name, Types.fresh ctx.gen)) params in
  let rec add = function
    | [] -> Result.Ok ()
    | (ctor : constructor) :: rest ->
        if lookup ctor.name.value ctx.ctors <> None then
          Result.Error
            (Error.make (Error.Duplicate_constructor ctor.name.value) ctor.loc)
        else
          let* _ = translate_list ctx subst ctor.args in
          let scheme = { params; args = ctor.args; result_name } in
          ctx.ctors <- (ctor.name.value, scheme) :: ctx.ctors;
          add rest
  in
  add constructors

let check_fields ctx record_name params field_decls =
  let subst = List.map (fun name -> (name, Types.fresh ctx.gen)) params in
  let rec collect acc = function
    | [] -> Result.Ok (List.rev acc)
    | (field : field_decl) :: rest ->
        if lookup field.name.value ctx.fields <> None then
          Result.Error
            (Error.make (Error.Duplicate_field field.name.value) field.loc)
        else if List.exists (fun (n, _) -> n = field.name.value) acc then
          Result.Error
            (Error.make (Error.Duplicate_field field.name.value) field.loc)
        else
          let* _ = translate ctx subst field.ty in
          collect ((field.name.value, field.ty) :: acc) rest
  in
  let* fields = collect [] field_decls in
  let record = { params; name = record_name; fields } in
  List.iter
    (fun (fname, _) -> ctx.fields <- (fname, { record }) :: ctx.fields)
    fields;
  Result.Ok ()

(** Pass 1: register every name and arity in the group so mutual mentions
    resolve. Pass 2: check constructors and fields. *)
let declare_group ctx (decls : type_decl list) =
  let rec register seen = function
    | [] -> Result.Ok ()
    | (decl : type_decl) :: rest ->
        if decl.name.value = "ref" then
          Result.Error (Error.make (Error.Reserved_type "ref") decl.name.loc)
        else if List.exists (fun n -> n = decl.name.value) seen then
          Result.Error
            (Error.make (Error.Duplicate_type decl.name.value) decl.name.loc)
        else
          let params =
            List.map (fun (param : ident) -> param.value) decl.params
          in
          ctx.types <- (decl.name.value, List.length params) :: ctx.types;
          ctx.type_decls <- decl :: ctx.type_decls;
          register (decl.name.value :: seen) rest
  in
  let rec check_bodies = function
    | [] -> Result.Ok ()
    | (decl : type_decl) :: rest ->
        let params =
          List.map (fun (param : ident) -> param.value) decl.params
        in
        let* () =
          match decl.body with
          | Variant constructors ->
              check_constructors ctx decl.name.value params constructors
          | Record fields -> check_fields ctx decl.name.value params fields
        in
        check_bodies rest
  in
  let* () = register [] decls in
  check_bodies decls

let mono_scheme body = { quant = []; body }

(** [ref : 'a -> 'a ref], quantified. *)
let make_ref_scheme () =
  let gen = Types.create () in
  let a = Types.fresh gen in
  match Types.repr a with
  | Var v ->
      { quant = [ v.id ]; body = Types.Arrow (a, Types.Constr ([ a ], "ref")) }
  | _ -> mono_scheme Types.Unit

(** [ref] is always in scope. Printers are optional via [~builtins]. *)
let ref_env = [ ("ref", make_ref_scheme ()) ]

let builtin_env =
  [
    ("print_bool", mono_scheme (Types.Arrow (Types.Bool, Types.Unit)));
    ("print_int", mono_scheme (Types.Arrow (Types.Int, Types.Unit)));
  ]
  @ ref_env

let rec member name = function
  | [] -> false
  | found :: rest -> found = name || member name rest

let rec visible seen env acc =
  match env with
  | [] -> acc
  | (name, scheme) :: rest ->
      if member name seen then visible seen rest acc
      else
        visible (name :: seen) rest
          ({ name; ty = Types.show scheme.body } :: acc)

let fresh_ctx ?(hover = false) mode =
  {
    gen = Types.create ();
    mode;
    types = [ ("ref", 1) ];
    ctors = [];
    fields = [];
    warnings = [];
    type_decls = [];
    type_spans = (if hover then Some [] else None);
  }

let spans_of ctx =
  match ctx.type_spans with None -> [] | Some spans -> List.rev spans

let origin =
  { file = ""; start_line = 1; start_col = 1; end_line = 1; end_col = 1 }

let expr ?(mode = Levels) (expression : Syntax.expr) =
  Error.protect expression.loc (fun () ->
      let ctx = fresh_ctx mode in
      match infer ctx ref_env expression with
      | Error _ as err -> err
      | Ok ty -> Result.Ok (ty, ctx.warnings))

let check_program ?(mode = Levels) ?(builtins = false) ?(hover = false) decls =
  let ctx = fresh_ctx ~hover mode in
  let rec loop env acc = function
    | [] ->
        Result.Ok (List.rev acc, ctx.warnings, env, ctx.type_decls, spans_of ctx)
    | decl :: rest -> (
        match decl.value with
        | DExpr expr ->
            let* ty = under_let ctx (fun () -> infer ctx env expr) in
            let ty =
              if is_value expr then (generalize ctx env ty).body
              else (
                Types.mark_weak_at (Types.level ctx.gen) ty;
                Unify.lower (Types.level ctx.gen) ty;
                ty)
            in
            loop env (ty :: acc) rest
        | DLet bindings ->
            let* env = bind_let ctx env bindings in
            loop env acc rest
        | DLet_rec bindings ->
            let* env = bind_let_rec ctx env bindings in
            loop env acc rest
        | DType decls ->
            let* () = declare_group ctx decls in
            loop env acc rest)
  in
  let start = if builtins then builtin_env else ref_env in
  loop start [] decls

let program ?mode ?builtins (decls : Syntax.program) =
  let loc = match decls with decl :: _ -> decl.loc | [] -> origin in
  Error.protect loc (fun () ->
      match check_program ?mode ?builtins decls with
      | Error _ as err -> err
      | Ok (tys, warnings, _, _, _) -> Result.Ok (tys, warnings))

let program_hover ?mode ?builtins (decls : Syntax.program) =
  let loc = match decls with decl :: _ -> decl.loc | [] -> origin in
  Error.protect loc (fun () ->
      match check_program ?mode ?builtins ~hover:true decls with
      | Error _ as err -> err
      | Ok (tys, warnings, _, _, spans) -> Result.Ok (tys, warnings, spans))

let environment ?mode ?builtins (decls : Syntax.program) =
  let loc = match decls with decl :: _ -> decl.loc | [] -> origin in
  Error.protect loc (fun () ->
      match check_program ?mode ?builtins decls with
      | Error _ as err -> err
      | Ok (_, _, env, decls, _) -> Result.Ok (visible [] env [], List.rev decls))
