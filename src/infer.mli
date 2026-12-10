(** How [let] chooses its generic variables. *)
type mode =
  | Oracle
      (** A variable is generic when it occurs in the binding's type and is not
          free in the surrounding environment. This scans the whole environment.
      *)
  | Levels
      (** A variable is generic when its level is deeper than the [let]. This is
          the algorithm [expr] and [program] use unless [mode] says otherwise.
      *)

type binding_view = { name : string; ty : string }
(** A value still in scope. [ty] uses ['a], ['b], and so on. *)

val expr :
  ?mode:mode -> Syntax.expr -> (Types.t * Error.warning list, Error.t) result
(** The type of [expr] in the empty environment, with pattern warnings from
    every [match]. [let] generalizes; a lambda-bound variable does not. Each use
    of a polymorphic name gets fresh type variables. The default [mode] is
    [Levels]. This function does not raise. *)

val program :
  ?mode:mode ->
  ?builtins:bool ->
  Syntax.program ->
  (Types.t list * Error.warning list, Error.t) result
(** Check [program]. [Ok] is the type of each top-level expression, in order,
    and the pattern warnings. [let] and [type] are checked and kept for later
    phrases. [let rec] is monomorphic while its body is checked, and generalized
    afterwards. The default [mode] is [Levels]. When [builtins] is true,
    [print_int] and [print_bool] are in scope. This function does not raise. *)

val program_hover :
  ?mode:mode ->
  ?builtins:bool ->
  Syntax.program ->
  ( Types.t list * Error.warning list * (Syntax.location * string) list,
    Error.t )
  result
(** Like [program], and also collect [(location, printed type)] for every
    expression and value binding name. The side table is filled only on this
    path so ordinary [program] pays nothing. Types use canonical ['a], ['b], …
    names. *)

val environment :
  ?mode:mode ->
  ?builtins:bool ->
  Syntax.program ->
  (binding_view list * Syntax.type_decl list, Error.t) result
(** The value bindings and type declarations visible at the end of [program]. A
    name that is bound twice appears once, with the later type. The default
    [mode] is [Levels]. This function does not raise. *)
