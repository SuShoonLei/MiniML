(** Load the prelude and run, check, or answer one REPL phrase. *)

type config = { strict : bool; dump_ast : bool; dump_types : bool }
(** How a phrase is reported. [strict] turns a missing pattern into an error.
    [dump_ast] prints the phrase. [dump_types] prints each expression's type. *)

val default : config
(** Warnings stay warnings, and nothing is dumped. *)

type request =
  | Run of config * string
  | Check of config * string
  | Repl of config
      (** One invocation: run a file, check a file, or start the REPL. *)

val usage : string
(** The text printed for a bad command line. It ends with a newline. *)

val parse_args : string list -> (request, string) result
(** Read the arguments after the program name. [Error] is [usage]. *)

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
