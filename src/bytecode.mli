(** Flat bytecode for the MiniML VM. *)

(** One instruction. See [bytecode.ml] for one-line meanings. *)
type instr =
  | Const_int of int
  | Const_bool of bool
  | Const_unit
  | Const_string of string
  | Const_char of char
  | Load of int
  | Load_free of int
  | Store of int
  | Pop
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
  | Jump of int
  | Jump_if_false of int
  | Make_closure of { entry : int; frees : int; locals : int }
  | Set_free of int
  | Call
  | Tail_call
  | Return
  | Halt
  | Make_tuple of int
  | Get_field of int
  | Make_constr of { tag : int; name : string; arity : int }
  | Constr_arg
  | Is_constr of int
  | Switch_constr of { cases : (int * int) list; default_off : int }
  | Switch_int of { cases : (int * int) list; default_off : int }
  | Switch_bool of { true_off : int; false_off : int }
  | Match_fail
  | Make_record of string array
  | Ref
  | Deref
  | Assign
  | String_len
  | String_get
  | Char_code
  | Char_chr

type chunk = {
  code : instr array;
  locs : Syntax.location array;
      (** Parallel to [code]: location of each instr. *)
  main_locals : int;  (** Local slots for the top-level script. *)
}
(** A compiled program. Execution starts at PC 0 with [main_locals] slots. *)

val show : chunk -> string
(** Print bytecode for [--dump-bytecode]. *)
