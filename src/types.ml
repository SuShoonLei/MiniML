type t =
  | Var of var
  | Int
  | Bool
  | Unit
  | Arrow of t * t
  | Tuple of t list
  | Constr of t list * string

and var = {
  id : int;
  mutable level : int;
  mutable link : t option;
  mutable weak : bool;
}

type gen = { mutable next_id : int; mutable level : int }

let create () = { next_id = 0; level = 0 }

let fresh gen =
  let id = gen.next_id in
  gen.next_id <- id + 1;
  Var { id; level = gen.level; link = None; weak = false }

let level gen = gen.level
let set_level gen level = gen.level <- level
let enter_level gen = gen.level <- gen.level + 1
let leave_level gen = gen.level <- gen.level - 1

let rec repr t =
  match t with
  | Var ({ link = Some next; _ } as v) ->
      let root = repr next in
      v.link <- Some root;
      root
  | Var _ | Int | Bool | Unit | Arrow _ | Tuple _ | Constr _ -> t

let var_name ~weak n =
  let letter = Char.chr (Char.code 'a' + (n mod 26)) in
  let suffix = n / 26 in
  let tick = if weak then "'_" else "'" in
  let name = tick ^ String.make 1 letter in
  if suffix = 0 then name else name ^ string_of_int suffix

type namer = { mutable next : int; table : (int, string) Hashtbl.t }

let namer () = { next = 0; table = Hashtbl.create 8 }

let name_of namer (v : var) =
  match Hashtbl.find_opt namer.table v.id with
  | Some name -> name
  | None ->
      let name = var_name ~weak:v.weak namer.next in
      namer.next <- namer.next + 1;
      Hashtbl.add namer.table v.id name;
      name

let rec show_ty namer t =
  match repr t with
  | Var v -> name_of namer v
  | Int -> "int"
  | Bool -> "bool"
  | Unit -> "unit"
  | Arrow (left, right) ->
      (* [let] forces left-to-right naming. Native code evaluates [^] arguments
         from right to left, which would name ['b] before ['a]. *)
      let left = show_arrow_left namer left in
      let right = show_ty namer right in
      left ^ " -> " ^ right
  | Tuple [] -> "()"
  | Tuple ts -> String.concat " * " (List.map (show_star namer) ts)
  | Constr ([], name) -> name
  | Constr ([ arg ], name) -> show_atom namer arg ^ " " ^ name
  | Constr (args, name) ->
      "(" ^ String.concat ", " (List.map (show_ty namer) args) ^ ") " ^ name

and show_atom namer t =
  match repr t with
  | Arrow _ | Tuple _ -> "(" ^ show_ty namer t ^ ")"
  | Var _ | Int | Bool | Unit | Constr _ -> show_ty namer t

and show_arrow_left namer t =
  match repr t with
  | Arrow _ -> "(" ^ show_ty namer t ^ ")"
  | Var _ | Int | Bool | Unit | Tuple _ | Constr _ -> show_ty namer t

and show_star namer t =
  match repr t with
  | Arrow _ -> "(" ^ show_ty namer t ^ ")"
  | Var _ | Int | Bool | Unit | Tuple _ | Constr _ -> show_ty namer t

(** Mark variables that sit deeper than [limit] as weak. Those are the ones a
    following [generalize] would have quantified. *)
let rec mark_weak_at limit t =
  match repr t with
  | Var v -> if v.level > limit then v.weak <- true
  | Int | Bool | Unit -> ()
  | Arrow (left, right) ->
      mark_weak_at limit left;
      mark_weak_at limit right
  | Tuple ts -> List.iter (mark_weak_at limit) ts
  | Constr (ts, _) -> List.iter (mark_weak_at limit) ts

let mark_weak t = mark_weak_at (-1) t

let show t =
  let namer = namer () in
  show_ty namer t

let show_scheme _quant ty = show ty

let show_pair left right =
  let namer = namer () in
  let left = show_ty namer left in
  let right = show_ty namer right in
  (left, right)

let rec equal a b =
  match (repr a, repr b) with
  | Var v1, Var v2 -> v1.id = v2.id
  | Int, Int | Bool, Bool | Unit, Unit -> true
  | Arrow (a1, b1), Arrow (a2, b2) -> equal a1 a2 && equal b1 b2
  | Tuple xs, Tuple ys -> equal_list xs ys
  | Constr (xs, n1), Constr (ys, n2) -> n1 = n2 && equal_list xs ys
  | _, _ -> false

and equal_list xs ys =
  match (xs, ys) with
  | [], [] -> true
  | x :: xs, y :: ys -> equal x y && equal_list xs ys
  | _, _ -> false
