(** Parentheses in this printer mark compound AST nodes. They are not a guess at
    the original source. *)

open Syntax

let binop = function
  | Or -> "||"
  | And -> "&&"
  | Eq -> "="
  | Ne -> "<>"
  | Lt -> "<"
  | Le -> "<="
  | Gt -> ">"
  | Ge -> ">="
  | Add -> "+"
  | Sub -> "-"
  | Mul -> "*"
  | Div -> "/"
  | Mod -> "mod"
  | Assign -> ":="

let rec pattern p = pattern_desc p.value

and pattern_desc = function
  | PWildcard -> "_"
  | PVar name -> name
  | PInt n -> string_of_int n
  | PBool true -> "true"
  | PBool false -> "false"
  | PTuple ps -> "(" ^ String.concat ", " (List.map pattern ps) ^ ")"
  | PConstr (name, None) -> name.value
  | PConstr (name, Some arg) -> name.value ^ " " ^ pattern_arg arg

and pattern_arg arg =
  match arg.value with
  | PTuple _ -> pattern arg
  | PConstr (_, Some _) -> "(" ^ pattern arg ^ ")"
  | _ -> pattern arg

let rec expr e = expr_desc e.value

and expr_desc = function
  | EInt n -> string_of_int n
  | EBool true -> "true"
  | EBool false -> "false"
  | EUnit -> "()"
  | EVar name -> name
  | EFun (params, body) -> "(fun " ^ idents params ^ " -> " ^ expr body ^ ")"
  | EApp (func, arg) -> "(" ^ expr func ^ " " ^ expr arg ^ ")"
  | ELet (bindings, body) ->
      "(let " ^ bindings_text bindings ^ " in " ^ expr body ^ ")"
  | ELet_rec (bindings, body) ->
      "(let rec " ^ bindings_text bindings ^ " in " ^ expr body ^ ")"
  | EIf (cond, yes, no) ->
      "(if " ^ expr cond ^ " then " ^ expr yes ^ " else " ^ expr no ^ ")"
  | EBinop (left, op, right) ->
      "(" ^ expr left ^ " " ^ binop op.value ^ " " ^ expr right ^ ")"
  | EUnop (op, arg) -> (
      match op.value with
      | Neg -> "(-" ^ expr arg ^ ")"
      | Deref -> "(!" ^ expr arg ^ ")")
  | ETuple es -> "(" ^ String.concat ", " (List.map expr es) ^ ")"
  | EConstr (name, None) -> name.value
  | EConstr (name, Some arg) -> "(" ^ name.value ^ " " ^ expr arg ^ ")"
  | EMatch (scrut, arms) ->
      "(match " ^ expr scrut ^ " with "
      ^ String.concat " " (List.map arm arms)
      ^ ")"
  | ERecord fields -> "{ " ^ field_binds fields ^ " }"
  | EField (e, name) -> "(" ^ expr e ^ "." ^ name.value ^ ")"
  | EUpdate (e, fields) -> "{ " ^ expr e ^ " with " ^ field_binds fields ^ " }"
  | ESeq (left, right) -> "(" ^ expr left ^ "; " ^ expr right ^ ")"

and field_binds fields =
  String.concat "; "
    (List.map
       (fun (f : field_bind) -> f.name.value ^ " = " ^ expr f.expr)
       fields)

and arm a = "| " ^ pattern a.pattern ^ " -> " ^ expr a.body
and idents ps = String.concat " " (List.map (fun p -> p.value) ps)

and show_binding (b : binding) =
  let params = match b.params with [] -> "" | ps -> " " ^ idents ps in
  b.name.value ^ params ^ " = " ^ expr b.body

and bindings_text bs = String.concat " and " (List.map show_binding bs)

let rec ty t =
  match t.value with
  | TInt -> "int"
  | TBool -> "bool"
  | TUnit -> "unit"
  | TVar name -> "'" ^ name
  | TConstr ([], name) -> name.value
  | TConstr ([ arg ], name) -> ty_atom arg ^ " " ^ name.value
  | TConstr (args, name) ->
      "(" ^ String.concat ", " (List.map ty args) ^ ") " ^ name.value
  | TArrow (left, right) -> ty_arrow_left left ^ " -> " ^ ty right
  | TTuple ts -> String.concat " * " (List.map ty_star ts)

and ty_atom t =
  match t.value with TArrow _ | TTuple _ -> "(" ^ ty t ^ ")" | _ -> ty t

and ty_arrow_left t =
  match t.value with TArrow _ -> "(" ^ ty t ^ ")" | _ -> ty t

and ty_star t = match t.value with TArrow _ -> "(" ^ ty t ^ ")" | _ -> ty t

let tyvar id = "'" ^ id.value

let type_params = function
  | [] -> ""
  | [ p ] -> tyvar p ^ " "
  | ps -> "(" ^ String.concat ", " (List.map tyvar ps) ^ ") "

let constructor_arg t =
  match t.value with TTuple _ -> "(" ^ ty t ^ ")" | _ -> ty t

let constructor c =
  match c.args with
  | [] -> c.name.value
  | [ arg ] -> (
      match arg.value with
      | TTuple _ -> c.name.value ^ " of (" ^ ty arg ^ ")"
      | _ -> c.name.value ^ " of " ^ ty arg)
  | args ->
      c.name.value ^ " of "
      ^ String.concat " * " (List.map constructor_arg args)

let field_decl (f : field_decl) = f.name.value ^ " : " ^ ty f.ty

let type_body = function
  | Variant ctors -> String.concat " | " (List.map constructor ctors)
  | Record fields ->
      "{ " ^ String.concat "; " (List.map field_decl fields) ^ " }"

let type_decl d =
  "type " ^ type_params d.params ^ d.name.value ^ " = " ^ type_body d.body

let type_def d = type_params d.params ^ d.name.value ^ " = " ^ type_body d.body

let type_group = function
  | [] -> ""
  | first :: rest ->
      "type " ^ type_def first
      ^ String.concat "" (List.map (fun d -> "\nand " ^ type_def d) rest)

let decl d =
  match d.value with
  | DLet bindings -> "let " ^ bindings_text bindings
  | DLet_rec bindings -> "let rec " ^ bindings_text bindings
  | DType decls -> type_group decls
  | DExpr e -> expr e

let program decls = String.concat "\n" (List.map decl decls)

let rec value v =
  match v with
  | Eval.VInt n -> string_of_int n
  | Eval.VBool true -> "true"
  | Eval.VBool false -> "false"
  | Eval.VUnit -> "()"
  | Eval.VTuple vs -> "(" ^ String.concat ", " (List.map value vs) ^ ")"
  | Eval.VConstr (name, None) -> name
  | Eval.VConstr (name, Some arg) -> name ^ " " ^ constr_arg arg
  | Eval.VRecord fields ->
      "{ "
      ^ String.concat "; "
          (List.map (fun (name, v) -> name ^ " = " ^ value v) fields)
      ^ " }"
  | Eval.VRef cell -> "ref " ^ ref_arg !cell
  | Eval.VFun _ | Eval.VPrim _ -> "<fun>"

and constr_arg arg =
  match arg with
  | Eval.VTuple _ -> value arg
  | Eval.VConstr (_, Some _) -> "(" ^ value arg ^ ")"
  | Eval.VRecord _ -> "(" ^ value arg ^ ")"
  | Eval.VRef _ -> "(" ^ value arg ^ ")"
  | Eval.VFun _ | Eval.VPrim _ -> "(<fun>)"
  | _ -> value arg

and ref_arg arg =
  match arg with
  | Eval.VTuple _
  | Eval.VConstr (_, Some _)
  | Eval.VRecord _ | Eval.VRef _ | Eval.VFun _ | Eval.VPrim _ ->
      "(" ^ value arg ^ ")"
  | _ -> value arg
