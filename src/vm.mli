(** Stack-based bytecode virtual machine. *)

type value
(** A VM value: int, bool, unit, flat closure, or builtin primitive. *)

val show_value : value -> string
(** Print a value the same way the AST interpreter does for this subset. *)

val default_max_frames : int
(** Default call-frame depth limit: one million. *)

val run :
  ?max_frames:int ->
  ?output:(string -> unit) ->
  Bytecode.chunk ->
  (value list, Error.t) result
(** Run [chunk] starting at PC 0. [Ok] is the values left on the stack at the
    final [Return] from the top-level script (each top-level expression).
    Exceeding [max_frames] is [Stack_overflow]. Division by zero uses the
    instruction's source location. The main loop never uses OCaml recursion for
    MiniML calls. *)
