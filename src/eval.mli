(** Call-by-value evaluation.

    Arguments, operands, and tuple components are evaluated from left to right.
    [&&] and [||] evaluate the right operand only when the left one does not
    decide the result. The body of a function, either branch of [if], the chosen
    [match] arm, and the body of [let] are evaluated in tail position. *)

type env
(** Bindings captured by a closure, or in scope at the top level. *)

type prim
(** [print_int] or [print_bool]. Both return [unit]. *)

(** A runtime value. Integers are OCaml [int] values (63-bit on 64-bit
    platforms). [VConstr]'s argument is absent for a nullary constructor. [VFun]
    is a closure; [params] are the parameters still waiting for arguments.
    [VPrim] is a built-in function. *)
type value =
  | VInt of int
  | VBool of bool
  | VUnit
  | VTuple of value list
  | VConstr of string * value option
  | VRecord of (string * value) list
  | VRef of value ref
  | VFun of env * string list * Syntax.expr
  | VPrim of prim

type world
(** The top-level environment and the constructors declared so far. *)

val initial : world
(** [print_int] and [print_bool], and no constructors. *)

val with_output : (string -> unit) -> (unit -> 'a) -> 'a
(** [with_output write run] sends built-in printing to [write] while [run]
    executes, then restores the previous writer. *)

val expr : Syntax.expr -> (value, Error.t) result
(** Evaluate [expr] with an empty environment. Division by zero and a failed
    [match] are runtime errors. Applying a non-function, or building a
    constructor with the wrong arity, is an internal error. *)

val exec : world -> Syntax.program -> (world * value list, Error.t) result
(** Evaluate [program] starting from [world]. [Ok] is the resulting world and
    the value of each top-level expression, in order. *)

val program : Syntax.program -> (value list, Error.t) result
(** Evaluate [program] with an empty environment. [Ok] is the value of each
    top-level expression, in order. [let] and [type] update the environment and
    contribute no value. Errors are the same as for [expr]. *)
