(** MiniML language server (stdin/stdout JSON-RPC). *)

val run : ?input:in_channel -> ?output:out_channel -> unit -> unit
(** Load the prelude once, then serve until [exit]. Protocol bytes go only to
    [output] (default stdout). Logs go to stderr. Never raises to the caller. *)

(** Testing helpers. *)

type doc_state

val analyze :
  prelude:Minml.Syntax.program ->
  uri:string ->
  text:string ->
  Minml.Error.t list * Minml.Error.warning list

val hover_at :
  (Minml.Syntax.location * string) list ->
  line:int ->
  character:int ->
  string option

val handle_for_test :
  prelude:Minml.Syntax.program ->
  docs:(string, doc_state) Hashtbl.t ->
  out:Buffer.t ->
  Rpc.message ->
  unit
