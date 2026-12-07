(** The class of an error. *)
type kind =
  | Lex_error
  | Syntax_error
  | Type_error
  | Pattern_error
  | Runtime_error
  | Internal_error

(** Whether an unbound name is a value, a constructor, or a type. *)
type name_sort = Value | Constructor | Type_name

(** A static match problem. The string on [Non_exhaustive] is one missing
    pattern. *)
type match_issue = Non_exhaustive of string | Redundant_arm

(** The facts behind an error. This is data, not a finished sentence. *)
type payload =
  | Invalid_character of string
  | Invalid_integer of string
  | Unterminated_comment
  | Unexpected_token of string
  | Unexpected_end
  | Type_mismatch of { actual : string; expected : string }
  | Infinite_type
  | Unbound of { sort : name_sort; name : string; suggestion : string option }
  | Bad_type_arity of { name : string; expected : int; actual : int }
  | Duplicate_constructor of string
  | Duplicate_binding of string
  | Match_issue of match_issue
  | Division_by_zero
  | Match_failure
  | Applied_non_function
  | Bad_constructor_arity
  | Bad_primitive
  | Recursive_value
  | Nesting_too_deep
  | Unexpected_failure of string

type t = private { kind : kind; loc : Syntax.location; payload : payload }
(** One error. [kind] is determined by [payload]. Outside this module the record
    can be read and matched, and [make] is how it is built. *)

type warning = { loc : Syntax.location; issue : match_issue }
(** A non-fatal match diagnostic. Strict mode reports the same issue as an
    error. *)

val make : payload -> Syntax.location -> t
(** Build an error at [loc]. The kind follows from [payload]. *)

val render : source:string -> t -> string
(** Render [error] against the original [source]. The text starts with [Error:],
    names the file and the line/column range, reprints the source line, and puts
    a caret underline under the span. It ends with a newline. A span that falls
    outside [source] still renders. *)

val render_warning : source:string -> warning -> string
(** Render [warning] in the same layout, with a [Warning:] header. *)

val protect : Syntax.location -> (unit -> ('a, t) result) -> ('a, t) result
(** Run [f]. [Stack_overflow] is reported as [Nesting_too_deep]. Any other
    exception is reported as [Unexpected_failure], except [Out_of_memory], which
    is reraised. *)
