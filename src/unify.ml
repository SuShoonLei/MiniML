type failure = Infinite | Mismatch of Types.t * Types.t

(** Drop every variable inside [t] down to [level]. Unifying an outer variable
    with a type born inside a [let] must not leave those inner variables
    generic. *)
let rec lower level t =
  match Types.repr t with
  | Var v -> if v.level > level then v.level <- level
  | Int | Bool | Unit -> ()
  | Arrow (left, right) ->
      lower level left;
      lower level right
  | Tuple ts -> List.iter (lower level) ts
  | Constr (ts, _) -> List.iter (lower level) ts

let rec occurs id t =
  match Types.repr t with
  | Var v -> v.id = id
  | Int | Bool | Unit -> false
  | Arrow (left, right) -> occurs id left || occurs id right
  | Tuple ts -> List.exists (occurs id) ts
  | Constr (ts, _) -> List.exists (occurs id) ts

let bind (v : Types.var) t =
  if occurs v.id t then Error Infinite
  else (
    lower v.level t;
    v.link <- Some t;
    Ok ())

let rec unify t1 t2 =
  let t1 = Types.repr t1 in
  let t2 = Types.repr t2 in
  if t1 == t2 then Ok ()
  else
    match (t1, t2) with
    | Var v1, Var v2 when v1.id = v2.id -> Ok ()
    | Var v, t -> bind v t
    | t, Var v -> bind v t
    | Int, Int | Bool, Bool | Unit, Unit -> Ok ()
    | Arrow (a1, b1), Arrow (a2, b2) -> (
        match unify a1 a2 with Ok () -> unify b1 b2 | Error _ as err -> err)
    | Tuple xs, Tuple ys -> unify_list t1 t2 xs ys
    | Constr (xs, n1), Constr (ys, n2) when n1 = n2 -> unify_list t1 t2 xs ys
    | _, _ -> Error (Mismatch (t1, t2))

and unify_list t1 t2 xs ys =
  match (xs, ys) with
  | [], [] -> Ok ()
  | x :: xs, y :: ys -> (
      match unify x y with
      | Ok () -> unify_list t1 t2 xs ys
      | Error _ as err -> err)
  | _, _ -> Error (Mismatch (t1, t2))
