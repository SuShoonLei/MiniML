type location = {
  file : string;
  start_line : int;
  start_col : int;
  end_line : int;
  end_col : int;
}
(** A source span. Lines and columns are 1-based. Columns count Unicode code
    points. [end_col] is exclusive, so one character at column 6 is columns 6-7.
*)

type 'a located = { loc : location; value : 'a }
(** A value together with the span it came from. *)

type ident = string located
(** A name written in the source. Type variables omit the leading quote. *)

(** An infix operator: [||], [&&], [=], [<>], [<], [<=], [>], [>=], [+], [-],
    [*], [/], [mod], [:=]. *)
type binop_desc =
  | Or
  | And
  | Eq
  | Ne
  | Lt
  | Le
  | Gt
  | Ge
  | Add
  | Sub
  | Mul
  | Div
  | Mod
  | Assign

type binop = binop_desc located
(** An infix operator and the span of that operator token. *)

(** A prefix operator. [Neg] is unary minus. [Deref] is [!e]. *)
type unop_desc = Neg | Deref

type unop = unop_desc located
(** A prefix operator and the span of that operator token. *)

(** The shape of a pattern. [PConstr]'s argument is absent for a nullary
    constructor. *)
type pattern_desc =
  | PWildcard
  | PVar of string
  | PInt of int
  | PBool of bool
  | PTuple of pattern list
  | PConstr of ident * pattern option

and pattern = pattern_desc located
(** A pattern and the span it occupies. *)

and field_bind = { loc : location; name : ident; expr : expr }
(** A record field binding in a construction or update: [x = e]. *)

(** The shape of an expression. Integer literals are OCaml [int] values (63-bit
    on 64-bit platforms). [ELet] and [ELet_rec] hold a non-empty [and]-chain.
    [EFun] has one or more parameters. [EApp] is a single application. [ERecord]
    builds a record. [EField] is [e.x]. [EUpdate] is [{ e with ... }]. [ESeq] is
    [e1; e2]. *)
and expr_desc =
  | EInt of int
  | EBool of bool
  | EUnit
  | EVar of string
  | EFun of ident list * expr
  | EApp of expr * expr
  | ELet of binding list * expr
  | ELet_rec of binding list * expr
  | EIf of expr * expr * expr
  | EBinop of expr * binop * expr
  | EUnop of unop * expr
  | ETuple of expr list
  | EConstr of ident * expr option
  | EMatch of expr * arm list
  | ERecord of field_bind list
  | EField of expr * ident
  | EUpdate of expr * field_bind list
  | ESeq of expr * expr

and expr = expr_desc located
(** An expression and the span of the whole expression. *)

and binding = { loc : location; name : ident; params : ident list; body : expr }
(** One [ident param* = expr] clause. [params] is empty when there are none. *)

and arm = { loc : location; pattern : pattern; body : expr }
(** One [pattern -> expr] arm of a [match]. *)

(** The shape of a type written in a [type] declaration. [TVar] is a type
    variable without the quote. [TConstr] arguments are in source order and are
    empty for a nullary type name. *)
type type_expr_desc =
  | TInt
  | TBool
  | TUnit
  | TVar of string
  | TConstr of type_expr list * ident
  | TArrow of type_expr * type_expr
  | TTuple of type_expr list

and type_expr = type_expr_desc located
(** A type expression and its span. *)

type constructor = { loc : location; name : ident; args : type_expr list }
(** A data constructor. [args] is empty when there is no [of]. A star-separated
    [of] clause is one entry per type, which is one tuple argument at the value
    level. *)

type field_decl = { loc : location; name : ident; ty : type_expr }
(** One [name : type] field in a record type. Field names are globally unique.
*)

(** The right-hand side of a [type] declaration: variants or a record. *)
type type_body = Variant of constructor list | Record of field_decl list

type type_decl = {
  loc : location;
  params : ident list;
  name : ident;
  body : type_body;
}
(** A [type] declaration. [params] are the type variables, without quotes. *)

(** A top-level phrase: [let], [let rec], a [type]/[and] group, or an
    expression. [DType] holds one or more declarations from the same group. *)
type decl_desc =
  | DLet of binding list
  | DLet_rec of binding list
  | DType of type_decl list
  | DExpr of expr

type decl = decl_desc located
(** A declaration and its span. *)

type program = decl list
(** A source file: zero or more declarations, in order. *)
