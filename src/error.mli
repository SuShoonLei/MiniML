(** The class of an error. *)
type kind =
  | Lex_error
  | Syntax_error
  | Type_error
  | Pattern_error
  | Runtime_error
  | Internal_error

(** Whether an unbound name is a value, a constructor, a type, or a record
    field. *)
type name_sort = Value | Constructor | Type_name | Field

(** A static match problem. The string on [Non_exhaustive] is one missing
    pattern. *)
type match_issue = Non_exhaustive of string | Redundant_arm

(** A non-fatal diagnostic: match issues, or a sequence whose left side is not
    [unit]. *)
type warning_issue =
  | Non_exhaustive of string
  | Redundant_arm
  | Non_unit_sequence

(** The facts behind an error. This is data, not a finished sentence. *)
type payload =
  | Invalid_character of string
  | Invalid_integer of string
  | Unterminated_comment
  | Unexpected_token of string
  | Unexpected_end
  | Syntax_message of string
  | Type_mismatch of { actual : string; expected : string }
  | Infinite_type
  | Unbound of { sort : name_sort; name : string; suggestion : string option }
  | Bad_type_arity of { name : string; expected : int; actual : int }
  | Duplicate_constructor of string
  | Duplicate_type of string
  | Duplicate_binding of string
  | Duplicate_field of string
  | Missing_field of string
  | Foreign_field of { field : string; record : string }
  | Reserved_type of string
  | Match_issue of match_issue
  | Division_by_zero
  | Match_failure
  | Stack_overflow
  | Index_out_of_bounds
  | Applied_non_function
  | Bad_constructor_arity
  | Bad_primitive
  | Recursive_value
  | Nesting_too_deep
  | Unexpected_failure of string

type t = private { kind : kind; loc : Syntax.location; payload : payload }
(** One error. [kind] is determined by [payload]. Outside this module the record
    can be read and matched, and [make] is how it is built. *)

type warning = { loc : Syntax.location; issue : warning_issue }
(** A non-fatal diagnostic. Strict mode turns [Non_exhaustive] into an error. *)

val make : payload -> Syntax.location -> t
(** Build an error at [loc]. The kind follows from [payload]. *)

type color_mode =
  | Auto
  | Always
  | Never
      (** When diagnostics use ANSI color. [Auto] colors only if stderr is a
          terminal and [NO_COLOR] is unset or empty. *)

val color_mode : unit -> color_mode
(** The mode consulted by [render] and [render_warning]. Defaults to [Auto]. *)

val set_color_mode : color_mode -> unit
(** Change the mode for later renders. Error values themselves stay uncolored.
*)

val message : t -> string
(** One-line summary for tooling (LSP): headline plus body lines. *)

val warning_message : warning -> string
(** One-line warning summary for tooling. *)

val render : source:string -> t -> string
(** Render [error] against the original [source]. The text starts with [Error:],
    names the file and the line/column range, reprints the source line, and puts
    a caret underline under the span. It ends with a newline. A span that falls
    outside [source] still renders. When color is enabled, the [Error] label and
    caret are red and the line number is dimmed; plain output is otherwise
    unchanged. *)

val render_warning : source:string -> warning -> string
(** Render [warning] in the same layout, with a [Warning:] header. When color is
    enabled, the label and caret are yellow and the line number is dimmed. *)

val protect : Syntax.location -> (unit -> ('a, t) result) -> ('a, t) result
(** Run [f]. [Stack_overflow] is reported as [Nesting_too_deep]. Any other
    exception is reported as [Unexpected_failure], except [Out_of_memory], which
    is reraised. *)
