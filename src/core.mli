(** Desugared Core IR: unique binders, primitives, no surface sugar. *)

type id = { name : string; uid : int }
(** A binder or variable. [uid] is unique across a program. *)

(** Primitive operations. Division and mod keep their [expr] location for
    runtime errors. *)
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
      (** Constructor name, tag, optional payload pattern. *)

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
      (** Field index and source field name (for records) or ["#i"]. *)
  | Prim of prim * expr list
  | Seq of expr * expr
  | Match of expr * (pattern * expr) list
  | Record of string array * expr list
      (** Field names (for printing) and values in declaration order. *)

and expr = { loc : Syntax.location; node : expr_node }
(** A Core expression. [loc] is preserved for diagnostics. *)

type item =
  | Type of Syntax.type_decl list
  | Let of id * expr
  | Let_rec of (id * expr) list
  | Expr of expr

type program = item list

val fresh : string -> id
(** Allocate a binder with a fresh [uid]. *)

val reset_uids : unit -> unit
(** Reset the uid counter (tests). *)

val show_id : id -> string
val show_prim : prim -> string
val show_pattern : pattern -> string
val show_expr : expr -> string

val show_program : program -> string
(** Pretty-print Core for [--dump-core]. *)

val count_nodes : program -> int
(** Number of expression nodes in [program] (patterns excluded). *)
