(** Constant folding, dead-code elimination, and small-function inlining. *)

open Core

let inline_threshold = 12
let at e node = { e with node }

let rec size e =
  1
  +
  match e.node with
  | Lit_int _ | Lit_bool _ | Lit_unit | Var _ -> 0
  | Fun (_, b) -> size b
  | App (f, a) -> size f + size a
  | Let (_, r, b) -> size r + size b
  | Let_rec (binds, b) ->
      List.fold_left (fun n (_, e) -> n + size e) (size b) binds
  | If (c, t, f) -> size c + size t + size f
  | Tuple es | Constr (_, _, es) | Prim (_, es) | Record (_, es) ->
      List.fold_left (fun n e -> n + size e) 0 es
  | Proj (e, _, _) -> size e
  | Seq (a, b) -> size a + size b
  | Match (s, arms) -> List.fold_left (fun n (_, b) -> n + size b) (size s) arms

let rec free_in e =
  match e.node with
  | Lit_int _ | Lit_bool _ | Lit_unit -> []
  | Var id -> [ id ]
  | Fun (x, b) -> List.filter (fun y -> y.uid <> x.uid) (free_in b)
  | App (f, a) -> free_in f @ free_in a
  | Let (x, r, b) ->
      free_in r @ List.filter (fun y -> y.uid <> x.uid) (free_in b)
  | Let_rec (binds, b) ->
      let names = List.map fst binds in
      let is_rec y = List.exists (fun x -> x.uid = y.uid) names in
      let from_rhs =
        List.concat_map
          (fun (_, rhs) -> List.filter (fun y -> not (is_rec y)) (free_in rhs))
          binds
      in
      from_rhs @ List.filter (fun y -> not (is_rec y)) (free_in b)
  | If (c, t, f) -> free_in c @ free_in t @ free_in f
  | Tuple es | Constr (_, _, es) | Prim (_, es) | Record (_, es) ->
      List.concat_map free_in es
  | Proj (e, _, _) -> free_in e
  | Seq (a, b) -> free_in a @ free_in b
  | Match (s, arms) ->
      free_in s
      @ List.concat_map
          (fun (p, b) ->
            let bound = pat_binders p in
            List.filter
              (fun y -> not (List.exists (fun x -> x.uid = y.uid) bound))
              (free_in b))
          arms

and pat_binders = function
  | PWild | PInt _ | PBool _ -> []
  | PVar id -> [ id ]
  | PTuple ps -> List.concat_map pat_binders ps
  | PConstr (_, _, None) -> []
  | PConstr (_, _, Some p) -> pat_binders p

let uses id e = List.exists (fun y -> y.uid = id.uid) (free_in e)

let rec is_pure e =
  match e.node with
  | Lit_int _ | Lit_bool _ | Lit_unit | Var _ | Fun _ -> true
  | Tuple es | Constr (_, _, es) | Record (_, es) -> List.for_all is_pure es
  | Proj (e, _, _) -> is_pure e
  | App _ | Prim _ | Seq _ | Let _ | Let_rec _ | If _ | Match _ -> false

(* Structural equality ignoring location for fixpoint. *)
let rec eq_expr a b = eq_node a.node b.node

and eq_node a b =
  match (a, b) with
  | Lit_int x, Lit_int y -> x = y
  | Lit_bool x, Lit_bool y -> x = y
  | Lit_unit, Lit_unit -> true
  | Var x, Var y -> x.uid = y.uid
  | Fun (x, a), Fun (y, b) -> x.uid = y.uid && eq_expr a b
  | App (f, a), App (g, b) -> eq_expr f g && eq_expr a b
  | Let (x, r, b), Let (y, s, c) -> x.uid = y.uid && eq_expr r s && eq_expr b c
  | Let_rec (xs, b), Let_rec (ys, c) -> eq_binds xs ys && eq_expr b c
  | If (c1, t1, f1), If (c2, t2, f2) ->
      eq_expr c1 c2 && eq_expr t1 t2 && eq_expr f1 f2
  | Tuple xs, Tuple ys -> eq_list xs ys
  | Constr (n1, t1, xs), Constr (n2, t2, ys) ->
      n1 = n2 && t1 = t2 && eq_list xs ys
  | Proj (e1, i1, _), Proj (e2, i2, _) -> i1 = i2 && eq_expr e1 e2
  | Prim (p1, xs), Prim (p2, ys) -> p1 = p2 && eq_list xs ys
  | Seq (a1, b1), Seq (a2, b2) -> eq_expr a1 a2 && eq_expr b1 b2
  | Match (s1, a1), Match (s2, a2) -> eq_expr s1 s2 && eq_arms a1 a2
  | Record (n1, xs), Record (n2, ys) -> n1 = n2 && eq_list xs ys
  | ( ( Lit_int _ | Lit_bool _ | Lit_unit | Var _ | Fun _ | App _ | Let _
      | Let_rec _ | If _ | Tuple _ | Constr _ | Proj _ | Prim _ | Seq _
      | Match _ | Record _ ),
      _ ) ->
      false

and eq_list xs ys =
  match (xs, ys) with
  | [], [] -> true
  | x :: xs, y :: ys -> eq_expr x y && eq_list xs ys
  | _, _ -> false

and eq_binds xs ys =
  match (xs, ys) with
  | [], [] -> true
  | (x, a) :: xs, (y, b) :: ys -> x.uid = y.uid && eq_expr a b && eq_binds xs ys
  | _, _ -> false

and eq_arms xs ys =
  match (xs, ys) with
  | [], [] -> true
  | (p1, b1) :: xs, (p2, b2) :: ys -> p1 = p2 && eq_expr b1 b2 && eq_arms xs ys
  | _, _ -> false

let fold_int op a b =
  match op with
  | Add -> Some (a + b)
  | Sub -> Some (a - b)
  | Mul -> Some (a * b)
  | Div -> if b = 0 then None else Some (a / b)
  | Mod -> if b = 0 then None else Some (a mod b)
  | _ -> None

let fold_cmp op a b =
  match op with
  | Eq -> Some (a = b)
  | Ne -> Some (a <> b)
  | Lt -> Some (a < b)
  | Le -> Some (a <= b)
  | Gt -> Some (a > b)
  | Ge -> Some (a >= b)
  | _ -> None

let rec constant_fold e =
  let e = map_children constant_fold e in
  match e.node with
  | Prim (Neg, [ { node = Lit_int n; _ } ]) -> at e (Lit_int ~-n)
  | Prim (((Add | Sub | Mul | Div | Mod) as op), [ a; b ]) -> (
      match (a.node, b.node) with
      | Lit_int x, Lit_int y -> (
          match fold_int op x y with Some n -> at e (Lit_int n) | None -> e)
      | _ -> e)
  | Prim (((Eq | Ne | Lt | Le | Gt | Ge) as op), [ a; b ]) -> (
      match (a.node, b.node) with
      | Lit_int x, Lit_int y -> (
          match fold_cmp op x y with Some v -> at e (Lit_bool v) | None -> e)
      | Lit_bool x, Lit_bool y when op = Eq -> at e (Lit_bool (x = y))
      | Lit_bool x, Lit_bool y when op = Ne -> at e (Lit_bool (x <> y))
      | Lit_unit, Lit_unit when op = Eq -> at e (Lit_bool true)
      | Lit_unit, Lit_unit when op = Ne -> at e (Lit_bool false)
      | _ -> e)
  | If ({ node = Lit_bool true; _ }, t, _) -> t
  | If ({ node = Lit_bool false; _ }, _, f) -> f
  | _ -> e

and map_children f e =
  match e.node with
  | Lit_int _ | Lit_bool _ | Lit_unit | Var _ -> e
  | Fun (x, b) -> at e (Fun (x, f b))
  | App (a, b) -> at e (App (f a, f b))
  | Let (x, r, b) -> at e (Let (x, f r, f b))
  | Let_rec (binds, b) ->
      at e (Let_rec (List.map (fun (x, r) -> (x, f r)) binds, f b))
  | If (c, t, el) -> at e (If (f c, f t, f el))
  | Tuple es -> at e (Tuple (List.map f es))
  | Constr (n, t, es) -> at e (Constr (n, t, List.map f es))
  | Proj (a, i, name) -> at e (Proj (f a, i, name))
  | Prim (p, es) -> at e (Prim (p, List.map f es))
  | Seq (a, b) -> at e (Seq (f a, f b))
  | Match (s, arms) ->
      at e (Match (f s, List.map (fun (p, b) -> (p, f b)) arms))
  | Record (names, es) -> at e (Record (names, List.map f es))

let rec eliminate_dead e =
  let e = map_children eliminate_dead e in
  match e.node with
  | Let (x, rhs, body) when (not (uses x body)) && is_pure rhs -> body
  | _ -> e

let rec subst_id from_id to_id e =
  let go = subst_id from_id to_id in
  match e.node with
  | Var id when id.uid = from_id.uid -> at e (Var to_id)
  | Fun (x, _) when x.uid = from_id.uid -> e
  | Fun (x, b) -> at e (Fun (x, go b))
  | Let (x, r, b) ->
      let r = go r in
      if x.uid = from_id.uid then at e (Let (x, r, b))
      else at e (Let (x, r, go b))
  | Let_rec (binds, b) ->
      if List.exists (fun (x, _) -> x.uid = from_id.uid) binds then e
      else at e (Let_rec (List.map (fun (x, r) -> (x, go r)) binds, go b))
  | Match (s, arms) ->
      at e
        (Match
           ( go s,
             List.map
               (fun (p, b) ->
                 if List.exists (fun x -> x.uid = from_id.uid) (pat_binders p)
                 then (p, b)
                 else (p, go b))
               arms ))
  | _ -> map_children go e

let rec freshen e =
  match e.node with
  | Fun (x, b) ->
      let x' = fresh x.name in
      at e (Fun (x', freshen (subst_id x x' b)))
  | Let (x, r, b) ->
      let x' = fresh x.name in
      at e (Let (x', freshen r, freshen (subst_id x x' b)))
  | Let_rec (binds, b) ->
      let mapping = List.map (fun (x, _) -> (x, fresh x.name)) binds in
      let rename e =
        List.fold_left (fun e (x, x') -> subst_id x x' e) e mapping
      in
      let binds =
        List.map2 (fun (_, r) (_, x') -> (x', freshen (rename r))) binds mapping
      in
      at e (Let_rec (binds, freshen (rename b)))
  | Match (s, arms) ->
      at e
        (Match
           ( freshen s,
             List.map
               (fun (p, b) ->
                 let binders = pat_binders p in
                 let mapping = List.map (fun x -> (x, fresh x.name)) binders in
                 let p =
                   List.fold_left (fun p (x, x') -> rename_pat x x' p) p mapping
                 in
                 let b =
                   List.fold_left (fun b (x, x') -> subst_id x x' b) b mapping
                 in
                 (p, freshen b))
               arms ))
  | _ -> map_children freshen e

and rename_pat from_id to_id p =
  match p with
  | PVar id when id.uid = from_id.uid -> PVar to_id
  | PTuple ps -> PTuple (List.map (rename_pat from_id to_id) ps)
  | PConstr (n, t, Some p) -> PConstr (n, t, Some (rename_pat from_id to_id p))
  | _ -> p

let rec collect_args f acc =
  match f.node with App (g, a) -> collect_args g (a :: acc) | _ -> (f, acc)

let rec unwrap_params e =
  let rec go params e =
    match e.node with Fun (x, b) -> go (params @ [ x ]) b | _ -> (params, e)
  in
  go [] e

and wrap_fun params body =
  List.fold_right
    (fun p body -> { loc = body.loc; node = Fun (p, body) })
    params body

and inline_call loc params args body =
  let params, body = unwrap_params (freshen (wrap_fun params body)) in
  if List.length params <> List.length args then
    { loc; node = App (wrap_fun params body, List.hd args) }
  else
    List.fold_right2
      (fun p a body -> { loc; node = Let (p, a, body) })
      params args body

and apply_inline env e =
  match e.node with
  | Let (x, rhs, body) ->
      let rhs = apply_inline env rhs in
      let env' =
        match rhs.node with
        | Fun _ when size rhs <= inline_threshold + 1 -> (x, rhs) :: env
        | _ -> env
      in
      let body = apply_inline env' body in
      at e (Let (x, rhs, body))
  | App _ -> (
      let e = map_children (apply_inline env) e in
      let f, args = collect_args e [] in
      match f.node with
      | Var id -> (
          match List.find_opt (fun (x, _) -> x.uid = id.uid) env with
          | Some (_, lam) -> (
              match unwrap_params lam with
              | params, body
                when List.length params = List.length args
                     && size body <= inline_threshold ->
                  apply_inline env (inline_call e.loc params args body)
              | _ -> e)
          | None -> e)
      | Fun _ -> (
          match unwrap_params f with
          | params, body
            when List.length params = List.length args
                 && size body <= inline_threshold ->
              apply_inline env (inline_call e.loc params args body)
          | _ -> e)
      | _ -> e)
  | _ -> map_children (apply_inline env) e

let inline_small e = apply_inline [] e

let round e =
  let e1 = constant_fold e in
  let e2 = eliminate_dead e1 in
  inline_small e2

let expr e =
  let rec loop n e =
    if n <= 0 then e
    else
      let e' = round e in
      if eq_expr e e' then e else loop (n - 1) e'
  in
  loop 5 e

let program items =
  List.map
    (function
      | Type _ as t -> t
      | Let (x, e) -> Let (x, expr e)
      | Let_rec binds ->
          (* Do not inline across let-rec, but still fold/DCE inside. *)
          Let_rec (List.map (fun (x, e) -> (x, expr e)) binds)
      | Expr e -> Expr (expr e))
    items
