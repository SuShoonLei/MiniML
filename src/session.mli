(** Load the prelude and run, check, or answer one REPL phrase. *)

type backend =
  | Interpreter
  | Vm
      (** Evaluation backend for [run]. [Interpreter] is the AST walker; [Vm] is
          the bytecode virtual machine. *)

type config = {
  strict : bool;
  dump_ast : bool;
  dump_types : bool;
  color : Error.color_mode;
  backend : backend;
  dump_bytecode : bool;
  dump_core : bool;
  opt : bool;
  max_frames : int;
}
(** How a phrase is reported. [strict] turns a missing pattern into an error.
    [dump_ast] prints the phrase. [dump_types] prints each expression's type.
    [color] selects ANSI color for diagnostics ([Auto] by default). [backend],
    [dump_bytecode], [dump_core], and [opt] apply to [run]. [max_frames] caps VM
    call depth. *)

val default : config
(** Warnings stay warnings, interpreter backend, color [Auto]. *)

type request =
  | Run of config * string
  | Check of config * string
  | Repl of config
  | Lsp
      (** One invocation: run a file, check a file, start the REPL, or run the
          language server on stdin/stdout. *)

val usage : string
(** The text printed for a bad command line. It ends with a newline. *)

val parse_args : string list -> (request, string) result
(** Read the arguments after the program name. [Error] is [usage]. Accepts
    [--color=…], [--backend=interpreter|vm], and [--dump-bytecode]. *)

type answer = { status : int; stdout : string; stderr : string; quit : bool }
(** The text for the two streams, and whether the REPL should stop. [status] is
    0 when the phrase produced no error. *)

val run_source : config -> filename:string -> string -> answer
(** Type-check [source] from [filename] on top of the prelude, then evaluate it.
    Values and dumps go to [stdout]. Errors and warnings go to [stderr]. *)

val check_source : config -> filename:string -> string -> answer
(** Type-check [source] from [filename] on top of the prelude. Nothing is
    evaluated. *)

val run_file : config -> string -> answer
(** [run_source] on the contents of [path]. A missing file is an error. *)

val check_file : config -> string -> answer
(** [check_source] on the contents of [path]. A missing file is an error. *)

type state
(** Definitions kept by the REPL, including the prelude. *)

val boot : unit -> (state, Error.t) result
(** Load and evaluate the prelude. [Error] means the prelude itself failed. *)

val ready : string -> bool
(** [ready text] when [text] contains [;;] outside a comment. *)

val immediate : string -> bool
(** A one-line REPL command, or a [:type] whose expression is already complete.
*)

val phrase : config -> state -> string -> state * answer
(** Answer one REPL input. A failed phrase leaves [state] unchanged. *)
