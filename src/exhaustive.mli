type raw_ctor = {
  type_name : string;
  params : string list;
  name : string;
  args : Syntax.type_expr list;
}
(** A constructor as declared. [args] is empty when there is no [of]. Several
    arguments are one tuple at the value level. [params] are the type variables,
    without quotes. *)

(** The root of a pattern. Integers are [Hint]; there is no finite set of them.
*)
type head = Hint of int | Hbool of bool | Hunit | Htuple | Hctor of string

(** A pattern in the matrix. [Wild] is [_], a variable, or a hole in a witness.
*)
type pat = Wild | Con of head * pat list

(** The values a column can hold. [Data] may refer to itself through [arg]. *)
type space = Int | Bool | Unit | Tuple of space list | Data of data | Any

and data = { id : int; mutable ctors : ctor list }
(** [id] distinguishes one datatype from another while its definition is still
    being built. [ctors] may mention [Data] nodes, including this one. *)

and ctor = { name : string; arg : space option }
(** [arg] is absent for a nullary constructor. *)

val show_pat : pat -> string
(** Print [pat] the way a missing-pattern witness is shown. *)

val useful : pat list list -> space list -> pat list -> pat list option
(** [useful matrix spaces q] is [Some witness] when some value matches [q] and
    no row of [matrix]. Each row of [matrix] has the same width as [q], and
    [spaces] describes those columns. [None] means every value that matches [q]
    already matches some row. *)

val warnings :
  raw_ctor list ->
  Types.t ->
  Syntax.location ->
  Syntax.arm list ->
  Error.warning list
(** Warnings for one [match]. A missing case is [Non_exhaustive] with one
    witness. An arm that adds no values is [Redundant_arm]. This function does
    not raise. *)
