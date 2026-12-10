(** Convert between MiniML source locations and LSP positions.

    MiniML locations are 1-based lines and columns that count Unicode code
    points (see [Syntax.location]). LSP uses 0-based lines and UTF-16 code
    units.

    **ASCII-only limitation:** this module treats each OCaml [char] / code point
    as one UTF-16 unit. That is correct for ASCII MiniML sources (the language
    keywords and identifiers). Non-BMP characters or code points that need a
    UTF-16 surrogate pair are not handled. *)

val lsp_of_loc : Minml.Syntax.location -> Yojson.Safe.t
(** JSON [Range] for a MiniML location. *)

val contains : Minml.Syntax.location -> line:int -> character:int -> bool
(** Whether LSP position [(line, character)] (0-based, UTF-16) lies inside [loc]
    (converted as above). *)

val span_size : Minml.Syntax.location -> int
(** Approximate span length for picking the smallest enclosing hover range. *)
