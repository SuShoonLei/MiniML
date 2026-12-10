(** Core IR: unique binders and a small expression language. *)

type id = { name : string; uid : int }

type prim =
  | Neg
  | Add
  | Sub
  | Mul
  | Div
  | Mod
  | Eq
  | Ne
  | Lt
  | Le
  | Gt
  | Ge
  | Ref
  | Deref
  | Assign

type pattern =
  | PWild
  | PVar of id
  | PInt of int
  | PBool of bool
  | PTuple of pattern list
  | PConstr of string * int * pattern option

type expr_node =
  | Lit_int of int
  | Lit_bool of bool
  | Lit_unit
  | Var of id
  | Fun of id * expr
  | App of expr * expr
  | Let of id * expr * expr
  | Let_rec of (id * expr) list * expr
  | If of expr * expr * expr
  | Tuple of expr list
  | Constr of string * int * expr list
  | Proj of expr * int * string
  | Prim of prim * expr list
  | Seq of expr * expr
  | Match of expr * (pattern * expr) list
  | Record of string array * expr list

and expr = { loc : Syntax.location; node : expr_node }

type item =
  | Type of Syntax.type_decl list
  | Let of id * expr
  | Let_rec of (id * expr) list
  | Expr of expr

type program = item list

let uid_cell = ref 0
let reset_uids () = uid_cell := 0

let fresh name =
  let uid = !uid_cell in
  uid_cell := uid + 1;
  { name; uid }

let show_id id = Printf.sprintf "%s/%d" id.name id.uid

let show_prim = function
  | Neg -> "neg"
  | Add -> "+"
  | Sub -> "-"
  | Mul -> "*"
  | Div -> "/"
  | Mod -> "mod"
  | Eq -> "="
  | Ne -> "<>"
  | Lt -> "<"
  | Le -> "<="
  | Gt -> ">"
  | Ge -> ">="
  | Ref -> "ref"
  | Deref -> "!"
  | Assign -> ":="

let rec show_pattern = function
  | PWild -> "_"
  | PVar id -> show_id id
  | PInt n -> string_of_int n
  | PBool true -> "true"
  | PBool false -> "false"
  | PTuple ps -> "(" ^ String.concat ", " (List.map show_pattern ps) ^ ")"
  | PConstr (name, tag, None) -> Printf.sprintf "%s#%d" name tag
  | PConstr (name, tag, Some p) ->
      Printf.sprintf "%s#%d %s" name tag (show_pattern p)

let rec show_expr e = show_node e.node

and show_node = function
  | Lit_int n -> string_of_int n
  | Lit_bool true -> "true"
  | Lit_bool false -> "false"
  | Lit_unit -> "()"
  | Var id -> show_id id
  | Fun (x, body) -> "(fun " ^ show_id x ^ " -> " ^ show_expr body ^ ")"
  | App (f, a) -> "(" ^ show_expr f ^ " " ^ show_expr a ^ ")"
  | Let (x, rhs, body) ->
      "(let " ^ show_id x ^ " = " ^ show_expr rhs ^ " in " ^ show_expr body
      ^ ")"
  | Let_rec (binds, body) ->
      let one (x, rhs) = show_id x ^ " = " ^ show_expr rhs in
      "(let rec "
      ^ String.concat " and " (List.map one binds)
      ^ " in " ^ show_expr body ^ ")"
  | If (c, t, f) ->
      "(if " ^ show_expr c ^ " then " ^ show_expr t ^ " else " ^ show_expr f
      ^ ")"
  | Tuple es -> "(" ^ String.concat ", " (List.map show_expr es) ^ ")"
  | Constr (name, tag, []) -> Printf.sprintf "%s#%d" name tag
  | Constr (name, tag, args) ->
      Printf.sprintf "%s#%d %s" name tag
        (String.concat " " (List.map show_expr args))
  | Proj (e, i, name) -> "(" ^ show_expr e ^ ")." ^ name ^ "#" ^ string_of_int i
  | Prim (p, args) ->
      show_prim p ^ "(" ^ String.concat ", " (List.map show_expr args) ^ ")"
  | Seq (a, b) -> "(" ^ show_expr a ^ "; " ^ show_expr b ^ ")"
  | Match (s, arms) ->
      let arm (p, b) = show_pattern p ^ " -> " ^ show_expr b in
      "(match " ^ show_expr s ^ " with "
      ^ String.concat " | " (List.map arm arms)
      ^ ")"
  | Record (names, es) ->
      let fields =
        List.mapi
          (fun i e ->
            let n =
              if i < Array.length names then names.(i)
              else "_" ^ string_of_int i
            in
            n ^ " = " ^ show_expr e)
          es
      in
      "{ " ^ String.concat "; " fields ^ " }"

let show_item = function
  | Type _ -> "type …"
  | Let (x, e) -> "let " ^ show_id x ^ " = " ^ show_expr e
  | Let_rec binds ->
      let one (x, e) = show_id x ^ " = " ^ show_expr e in
      "let rec " ^ String.concat " and " (List.map one binds)
  | Expr e -> show_expr e

let show_program items = String.concat "\n" (List.map show_item items) ^ "\n"

let rec count_expr e =
  1
  +
  match e.node with
  | Lit_int _ | Lit_bool _ | Lit_unit | Var _ -> 0
  | Fun (_, body) -> count_expr body
  | App (f, a) -> count_expr f + count_expr a
  | Let (_, rhs, body) -> count_expr rhs + count_expr body
  | Let_rec (binds, body) ->
      List.fold_left (fun n (_, e) -> n + count_expr e) (count_expr body) binds
  | If (c, t, f) -> count_expr c + count_expr t + count_expr f
  | Tuple es | Constr (_, _, es) | Prim (_, es) | Record (_, es) ->
      List.fold_left (fun n e -> n + count_expr e) 0 es
  | Proj (e, _, _) -> count_expr e
  | Seq (a, b) -> count_expr a + count_expr b
  | Match (s, arms) ->
      List.fold_left (fun n (_, b) -> n + count_expr b) (count_expr s) arms

let count_nodes items =
  List.fold_left
    (fun n item ->
      match item with
      | Type _ -> n
      | Let (_, e) | Expr e -> n + count_expr e
      | Let_rec binds ->
          List.fold_left (fun n (_, e) -> n + count_expr e) n binds)
    0 items
