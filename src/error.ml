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

type t = { kind : kind; loc : Syntax.location; payload : payload }
(** One error. [kind] is determined by [payload]. Outside this module the record
    can be read and matched, and [make] is how it is built. *)

type warning = { loc : Syntax.location; issue : warning_issue }
(** A non-fatal diagnostic. Strict mode turns [Non_exhaustive] into an error. *)

let kind_of_payload = function
  | Invalid_character _ | Invalid_integer _ | Unterminated_comment -> Lex_error
  | Unexpected_token _ | Unexpected_end | Syntax_message _ -> Syntax_error
  | Type_mismatch _ | Infinite_type | Unbound _ | Bad_type_arity _
  | Duplicate_constructor _ | Duplicate_type _ | Duplicate_binding _
  | Duplicate_field _ | Missing_field _ | Foreign_field _ | Reserved_type _ ->
      Type_error
  | Match_issue _ -> Pattern_error
  | Division_by_zero | Match_failure | Stack_overflow | Index_out_of_bounds
  | Nesting_too_deep ->
      Runtime_error
  | Applied_non_function | Bad_constructor_arity | Bad_primitive
  | Recursive_value | Unexpected_failure _ ->
      Internal_error

let make payload loc = { kind = kind_of_payload payload; loc; payload }

(** [slice s start len] is the substring, or empty when that range is outside
    [s]. *)
let slice s start len =
  let n = String.length s in
  if start < 0 || len < 0 || start > n || len > n - start then ""
  else String.sub s start len

let strip_cr s =
  let n = String.length s in
  if n > 0 && s.[n - 1] = '\r' then slice s 0 (n - 1) else s

(** Split [source] into lines. Both LF and CRLF are line breaks. *)
let split_lines source =
  let n = String.length source in
  let rec loop i start acc =
    if i = n then List.rev (strip_cr (slice source start (i - start)) :: acc)
    else if source.[i] = '\n' then
      loop (i + 1) (i + 1) (strip_cr (slice source start (i - start)) :: acc)
    else loop (i + 1) start acc
  in
  loop 0 0 []

let rec line_at n lines =
  if n < 1 then None
  else
    match lines with
    | [] -> None
    | line :: rest -> if n = 1 then Some line else line_at (n - 1) rest

(** How many Unicode code points [s] contains. A broken byte counts as one. *)
let utf8_length s =
  let n = String.length s in
  let rec loop i count =
    if i >= n then count
    else
      let c = Char.code s.[i] in
      let width =
        if c < 0x80 then 1
        else if c land 0xE0 = 0xC0 then 2
        else if c land 0xF0 = 0xE0 then 3
        else if c land 0xF8 = 0xF0 then 4
        else 1
      in
      let width = if i + width > n then 1 else width in
      loop (i + width) (count + 1)
  in
  loop 0 0

let loc_phrase (loc : Syntax.location) =
  let lines =
    if loc.start_line = loc.end_line then
      Printf.sprintf "line %d" loc.start_line
    else Printf.sprintf "lines %d-%d" loc.start_line loc.end_line
  in
  Printf.sprintf "%s, %s, characters %d-%d" loc.file lines loc.start_col
    loc.end_col

(** Caret underline for [line]. Columns follow [Syntax.location]: 1-based, end
    exclusive. A span that runs onto later lines underlines the rest of this
    line. The caret never extends past the line, and it is never empty. *)
let caret_line ~gutter_width ~line ~start_col ~end_col ~multi =
  let cols = utf8_length line in
  let start =
    if start_col < 1 then 1
    else if start_col > cols + 1 then cols + 1
    else start_col
  in
  let stop_raw = if multi then cols + 1 else end_col in
  let stop =
    if stop_raw < start + 1 then start + 1
    else if stop_raw > cols + 1 then cols + 1
    else stop_raw
  in
  let width = stop - start in
  let width = if width < 1 then 1 else width in
  String.make (gutter_width + start - 1) ' ' ^ String.make width '^'

let name_sort_word = function
  | Value -> "value"
  | Constructor -> "constructor"
  | Type_name -> "type"
  | Field -> "field"

let match_body (issue : match_issue) =
  match issue with
  | Non_exhaustive witness ->
      [ "This pattern-match is not exhaustive."; "Missing pattern: " ^ witness ]
  | Redundant_arm -> [ "This match arm is redundant." ]

let warning_body (issue : warning_issue) =
  match issue with
  | Non_exhaustive witness ->
      [ "This pattern-match is not exhaustive."; "Missing pattern: " ^ witness ]
  | Redundant_arm -> [ "This match arm is redundant." ]
  | Non_unit_sequence ->
      [
        "This expression should have type unit.";
        "Its value is discarded by the sequence.";
      ]

let headline = function
  | Invalid_character _ | Unterminated_comment -> "Lex error"
  | Invalid_integer _ -> "Invalid integer"
  | Unexpected_token _ | Unexpected_end | Syntax_message _ -> "Syntax error"
  | Type_mismatch _ -> "Type mismatch"
  | Infinite_type -> "Infinite type"
  | Unbound { sort = Value; _ } -> "Unbound value"
  | Unbound { sort = Constructor; _ } -> "Unbound constructor"
  | Unbound { sort = Type_name; _ } -> "Unbound type"
  | Unbound { sort = Field; _ } -> "Unbound field"
  | Bad_type_arity _ -> "Wrong type-constructor arity"
  | Duplicate_constructor _ -> "Duplicate constructor"
  | Duplicate_type _ -> "Duplicate type"
  | Duplicate_binding _ -> "Duplicate pattern variable"
  | Duplicate_field _ -> "Duplicate field"
  | Missing_field _ -> "Missing field"
  | Foreign_field _ -> "Field from another record"
  | Reserved_type _ -> "Reserved type name"
  | Match_issue (Non_exhaustive _) -> "Non-exhaustive match"
  | Match_issue Redundant_arm -> "Redundant pattern"
  | Division_by_zero -> "Division by zero"
  | Match_failure -> "Match failure"
  | Stack_overflow -> "Stack overflow"
  | Index_out_of_bounds -> "Index out of bounds"
  | Nesting_too_deep -> "Nesting too deep"
  | Applied_non_function | Bad_constructor_arity | Bad_primitive
  | Recursive_value | Unexpected_failure _ ->
      "Internal error"

let body = function
  | Invalid_character ch -> [ "Invalid character: " ^ ch ]
  | Invalid_integer text ->
      [ "Integer " ^ text ^ " does not fit in a 63-bit int." ]
  | Unterminated_comment -> [ "This comment is not closed." ]
  | Unexpected_token tok -> [ "Unexpected token: " ^ tok ]
  | Unexpected_end -> [ "Unexpected end of input." ]
  | Syntax_message msg ->
      let n = String.length msg in
      let msg =
        if n > 0 && msg.[n - 1] = '\n' then String.sub msg 0 (n - 1) else msg
      in
      [ msg ]
  | Type_mismatch { actual; expected } ->
      [
        "This expression has type " ^ actual;
        "but an expression of type " ^ expected ^ " was expected";
      ]
  | Infinite_type -> [ "This expression has an infinite type." ]
  | Unbound { sort; name; suggestion } -> (
      let line = "Unbound " ^ name_sort_word sort ^ " " ^ name in
      match suggestion with
      | None -> [ line ]
      | Some candidate -> [ line; "Did you mean " ^ candidate ^ "?" ])
  | Bad_type_arity { name; expected; actual } ->
      let noun = if expected = 1 then "argument" else "arguments" in
      [
        Printf.sprintf "Type %s expects %d %s but was given %d." name expected
          noun actual;
      ]
  | Duplicate_constructor name ->
      [ "Constructor " ^ name ^ " is defined more than once." ]
  | Duplicate_type name ->
      [ "Type " ^ name ^ " is defined more than once in this group." ]
  | Duplicate_binding name ->
      [ "Variable " ^ name ^ " is bound twice in this pattern." ]
  | Duplicate_field name -> [ "Field " ^ name ^ " is defined more than once." ]
  | Missing_field name -> [ "Field " ^ name ^ " is missing from this record." ]
  | Foreign_field { field; record } ->
      [ "Field " ^ field ^ " does not belong to record type " ^ record ^ "." ]
  | Reserved_type name ->
      [
        "The type constructor " ^ name ^ " is built-in and cannot be redefined.";
      ]
  | Match_issue issue -> match_body issue
  | Division_by_zero -> [ "Division by zero." ]
  | Match_failure -> [ "Match failure." ]
  | Stack_overflow -> [ "stack overflow" ]
  | Index_out_of_bounds -> [ "index out of bounds" ]
  | Applied_non_function ->
      [ "This is a type-checker bug: a non-function was applied." ]
  | Bad_constructor_arity ->
      [
        "This is a type-checker bug: a constructor was applied with the wrong \
         arity.";
      ]
  | Bad_primitive ->
      [ "This is a type-checker bug: a primitive was used at the wrong type." ]
  | Recursive_value ->
      [
        "This is a type-checker bug: a recursive value was used while it was \
         being defined.";
      ]
  | Nesting_too_deep -> [ "This input is nested too deeply." ]
  | Unexpected_failure msg ->
      [ "This is a bug: an unexpected exception escaped: " ^ msg ]

let warning_headline = function
  | Non_exhaustive _ -> "Non-exhaustive match"
  | Redundant_arm -> "Redundant pattern"
  | Non_unit_sequence -> "Non-unit sequence"

type color_mode = Auto | Always | Never

let color_mode_ref = ref Auto
let color_mode () = !color_mode_ref
let set_color_mode mode = color_mode_ref := mode

let no_color_set () =
  match Sys.getenv_opt "NO_COLOR" with
  | Some value -> value <> ""
  | None -> false

let color_enabled () =
  match !color_mode_ref with
  | Never -> false
  | Always -> true
  | Auto -> (not (no_color_set ())) && Unix.isatty Unix.stderr

let ansi_reset = "\027[0m"
let ansi_red = "\027[31m"
let ansi_yellow = "\027[33m"
let ansi_dim = "\027[2m"
let paint enabled code text = if enabled then code ^ text ^ ansi_reset else text

let frame ~color ~accent source (loc : Syntax.location) =
  match line_at loc.start_line (split_lines source) with
  | None -> [ Printf.sprintf "  (no source line %d)" loc.start_line ]
  | Some line ->
      let number = string_of_int loc.start_line in
      let gutter_plain = Printf.sprintf "  %s | " number in
      let gutter = Printf.sprintf "  %s | " (paint color ansi_dim number) in
      let caret =
        caret_line
          ~gutter_width:(String.length gutter_plain)
          ~line ~start_col:loc.start_col ~end_col:loc.end_col
          ~multi:(loc.end_line > loc.start_line)
      in
      [ gutter ^ line; paint color accent caret ]

let finish ~accent label headline body source loc =
  let color = color_enabled () in
  let head =
    Printf.sprintf "%s: %s at %s" (paint color accent label) headline
      (loc_phrase loc)
  in
  let lines =
    (head :: frame ~color ~accent source loc)
    @ List.map (fun line -> "  " ^ line) body
  in
  String.concat "\n" lines ^ "\n"

let message err = String.concat " " (headline err.payload :: body err.payload)

let warning_message (w : warning) =
  String.concat " " (warning_headline w.issue :: warning_body w.issue)

let render ~source err =
  finish ~accent:ansi_red "Error" (headline err.payload) (body err.payload)
    source err.loc

let render_warning ~source warning =
  finish ~accent:ansi_yellow "Warning"
    (warning_headline warning.issue)
    (warning_body warning.issue)
    source warning.loc

let protect loc f =
  try f () with
  | Out_of_memory -> raise Out_of_memory
  | Stack_overflow -> Error (make Nesting_too_deep loc)
  | exn -> Error (make (Unexpected_failure (Printexc.to_string exn)) loc)
