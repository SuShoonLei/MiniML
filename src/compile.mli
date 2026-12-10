(** Compile MiniML into bytecode for the VM. *)

val program : Syntax.program -> (Bytecode.chunk, Error.t) result
(** Compile [program], including [type] declarations (constructor tags and
    record layouts), [match], tuples, records, refs, and sequences. Locals 0–2
    are reserved for [print_int], [print_bool], and [ref]. *)
