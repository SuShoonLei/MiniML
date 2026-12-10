(** Position conversion. See [pos.mli] for the ASCII / UTF-16 limitation. *)

(* MiniML: 1-based line, 1-based code-point column, end exclusive.
   LSP: 0-based line, 0-based UTF-16 character, end exclusive. *)

let to_lsp_line line = line - 1
let to_lsp_char col = col - 1
let of_lsp_line line = line + 1
let of_lsp_char character = character + 1

let position ~line ~character =
  `Assoc [ ("line", `Int line); ("character", `Int character) ]

let lsp_of_loc (loc : Minml.Syntax.location) =
  `Assoc
    [
      ( "start",
        position
          ~line:(to_lsp_line loc.start_line)
          ~character:(to_lsp_char loc.start_col) );
      ( "end",
        position ~line:(to_lsp_line loc.end_line)
          ~character:(to_lsp_char loc.end_col) );
    ]

let contains (loc : Minml.Syntax.location) ~line ~character =
  let l = of_lsp_line line in
  let c = of_lsp_char character in
  if l < loc.start_line || l > loc.end_line then false
  else if loc.start_line = loc.end_line then
    c >= loc.start_col && c < loc.end_col
  else if l = loc.start_line then c >= loc.start_col
  else if l = loc.end_line then c < loc.end_col
  else true

let span_size (loc : Minml.Syntax.location) =
  if loc.start_line = loc.end_line then loc.end_col - loc.start_col
  else
    (* Prefer fewer lines, then shorter last line. *)
    ((loc.end_line - loc.start_line) * 10_000) + loc.end_col
