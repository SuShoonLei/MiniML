(** A type. [Var] is a union-find cell. [Arrow], [Tuple], and [Constr] are
    concrete. [Constr] arguments are in order, and the string is the type name.
*)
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
(** One type variable. [id] does not change. [level] is the let-nesting depth
    copied from the generator. A variable is generic when its level is deeper
    than the [let] being generalized. [link] is the union-find parent. [weak] is
    set by the value restriction so the printer shows ['_a] instead of ['a]. *)

type gen
(** A source of fresh variables. Each new variable copies the generator's
    current level. *)

val create : unit -> gen
(** A generator at level 0. *)

val fresh : gen -> t
(** A new unbound variable at [gen]'s current level. *)

val level : gen -> int
(** The level copied onto variables created from now on. *)

val set_level : gen -> int -> unit
(** Set the level copied onto later variables. *)

val enter_level : gen -> unit
(** Make the next variables one [let] deeper. *)

val leave_level : gen -> unit
(** Return to the enclosing [let]. *)

val repr : t -> t
(** The end of [t]'s union-find chain, with path compression. *)

val show : t -> string
(** Print [t]. The first variable reached is ['a], the next is ['b], and so on.
    An arrow to the left of an arrow is parenthesized. *)

val show_scheme : int list -> t -> string
(** Print [t]. The quantifier list is ignored; [weak] flags on variables choose
    ['a] versus ['_a]. *)

val mark_weak : t -> unit
(** Mark every unbound variable in [t] as weak so [show] prints ['_a]. *)

val mark_weak_at : int -> t -> unit
(** Mark variables whose level is deeper than the limit as weak. *)

val show_pair : t -> t -> string * string
(** Print two types with one shared naming, walking the first type and then the
    second. A variable that occurs in both keeps a single name. *)

val equal : t -> t -> bool
(** Structural equality after following links. Two variables are equal when they
    are the same cell. *)
