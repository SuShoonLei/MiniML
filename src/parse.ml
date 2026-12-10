(** Turn a token list into an AST. Locations on the AST are the token spans, and
    columns stay code points because the lexer already counted them. Syntax
    errors use Menhir's per-state messages from [Parser_messages].
    [program_recovering] restarts after a top-level boundary. *)

open Syntax
module I = Parser.MenhirInterpreter

let max_errors = 20

let menhir_token = function
  | Lexer.Int n -> Parser.INT n
  | Lexer.Bool b -> Parser.BOOL b
  | Lexer.Ident s -> Parser.IDENT s
  | Lexer.Constr s -> Parser.CONSTR s
  | Lexer.Tyvar s -> Parser.TYVAR s
  | Lexer.Let -> Parser.LET
  | Lexer.Rec -> Parser.REC
  | Lexer.In -> Parser.IN
  | Lexer.Fun -> Parser.FUN
  | Lexer.If -> Parser.IF
  | Lexer.Then -> Parser.THEN
  | Lexer.Else -> Parser.ELSE
  | Lexer.Match -> Parser.MATCH
  | Lexer.With -> Parser.WITH
  | Lexer.Type -> Parser.TYPE
  | Lexer.Of -> Parser.OF
  | Lexer.And -> Parser.AND
  | Lexer.Mod -> Parser.MOD
  | Lexer.Plus -> Parser.PLUS
  | Lexer.Minus -> Parser.MINUS
  | Lexer.Star -> Parser.STAR
  | Lexer.Slash -> Parser.SLASH
  | Lexer.Eq -> Parser.EQ
  | Lexer.Ne -> Parser.NE
  | Lexer.Lt -> Parser.LT
  | Lexer.Le -> Parser.LE
  | Lexer.Gt -> Parser.GT
  | Lexer.Ge -> Parser.GE
  | Lexer.And_op -> Parser.AND_OP
  | Lexer.Or_op -> Parser.OR_OP
  | Lexer.Arrow -> Parser.ARROW
  | Lexer.Comma -> Parser.COMMA
  | Lexer.Semi -> Parser.SEMI
  | Lexer.Semi_semi -> Parser.SEMI_SEMI
  | Lexer.Dot -> Parser.DOT
  | Lexer.Colon -> Parser.COLON
  | Lexer.Colon_eq -> Parser.COLON_EQ
  | Lexer.Bang -> Parser.BANG
  | Lexer.Lbrace -> Parser.LBRACE
  | Lexer.Rbrace -> Parser.RBRACE
  | Lexer.Lparen -> Parser.LPAREN
  | Lexer.Rparen -> Parser.RPAREN
  | Lexer.Bar -> Parser.BAR
  | Lexer.Underscore -> Parser.UNDERSCORE
  | Lexer.Eof -> Parser.EOF

let point filename =
  { file = filename; start_line = 1; start_col = 1; end_line = 1; end_col = 1 }

let position_of (loc : location) ~start =
  if start then
    {
      Lexing.pos_fname = loc.file;
      pos_lnum = loc.start_line;
      pos_bol = 0;
      pos_cnum = loc.start_col;
    }
  else
    {
      Lexing.pos_fname = loc.file;
      pos_lnum = loc.end_line;
      pos_bol = 0;
      pos_cnum = loc.end_col;
    }

let message_of_state state =
  try Parser_messages.message state with Not_found -> "Syntax error.\n"

let syntax_error ~tok ~state =
  let msg = message_of_state state in
  Error.make (Error.Syntax_message msg) tok.Lexer.loc

let drop_eof tokens =
  match List.rev tokens with
  | { Lexer.desc = Lexer.Eof; _ } :: rest -> List.rev rest
  | _ -> tokens

let with_eof ~filename tokens =
  match List.rev tokens with
  | { Lexer.desc = Lexer.Eof; _ } :: _ -> tokens
  | { Lexer.loc; _ } :: _ -> tokens @ [ { Lexer.desc = Lexer.Eof; loc } ]
  | [] -> [ { Lexer.desc = Lexer.Eof; loc = point filename } ]

(** [true] when [tok] starts a new top-level recovery chunk. A nested [let] or
    [type] that happens to begin at column 1 is treated as a boundary too. *)
let is_start_boundary (tok : Lexer.token) =
  match tok.desc with
  | Lexer.Let | Lexer.Type -> tok.loc.start_col = 1
  | _ -> false

(** Split tokens into top-level chunks. A new chunk starts at column-1 [let] or
    [type], and after [;;] (the [;;] ends the previous chunk). *)
let segments tokens =
  let tokens = drop_eof tokens in
  let rec loop acc current = function
    | [] ->
        let segs =
          match current with [] -> acc | _ -> List.rev current :: acc
        in
        List.rev segs
    | ({ Lexer.desc = Lexer.Semi_semi; _ } as tok) :: rest ->
        let seg = List.rev (tok :: current) in
        loop (seg :: acc) [] rest
    | tok :: rest when is_start_boundary tok && current <> [] ->
        loop (List.rev current :: acc) [ tok ] rest
    | tok :: rest -> loop acc (tok :: current) rest
  in
  loop [] [] tokens

let run checkpoint0 ~filename tokens =
  let remaining = ref tokens in
  let last = ref None in
  let supplier () =
    match !remaining with
    | tok :: rest ->
        remaining := rest;
        last := Some tok;
        let startp = position_of tok.Lexer.loc ~start:true in
        let endp = position_of tok.Lexer.loc ~start:false in
        (menhir_token tok.Lexer.desc, startp, endp)
    | [] ->
        let loc =
          match !last with Some tok -> tok.Lexer.loc | None -> point filename
        in
        let tok = { Lexer.desc = Lexer.Eof; loc } in
        last := Some tok;
        let startp = position_of loc ~start:true in
        let endp = position_of loc ~start:false in
        (Parser.EOF, startp, endp)
  in
  let succeed ast = Result.Ok ast in
  let fail checkpoint =
    match checkpoint with
    | I.HandlingError env ->
        let state = I.current_state_number env in
        let tok =
          match !last with
          | Some tok -> tok
          | None -> { Lexer.desc = Lexer.Eof; loc = point filename }
        in
        Result.Error (syntax_error ~tok ~state)
    | _ ->
        let loc =
          match !last with Some tok -> tok.Lexer.loc | None -> point filename
        in
        Result.Error (Error.make (Error.Syntax_message "Syntax error.\n") loc)
  in
  I.loop_handle succeed fail supplier checkpoint0

let parse_tokens ~filename tokens =
  let tokens = with_eof ~filename tokens in
  let startp =
    match tokens with
    | tok :: _ -> position_of tok.Lexer.loc ~start:true
    | [] -> position_of (point filename) ~start:true
  in
  run (Parser.Incremental.program startp) ~filename tokens

let error_order (a : Error.t) (b : Error.t) =
  let c = compare a.loc.start_line b.loc.start_line in
  if c <> 0 then c else compare a.loc.start_col b.loc.start_col

let take_errors errors =
  let sorted = List.sort error_order errors in
  let rec take n acc = function
    | [] -> List.rev acc
    | _ when n <= 0 -> List.rev acc
    | e :: rest -> take (n - 1) (e :: acc) rest
  in
  take max_errors [] sorted

let program ~filename source =
  Error.protect (point filename) (fun () ->
      match Lexer.lex ~filename source with
      | Result.Error err -> Result.Error err
      | Result.Ok tokens -> parse_tokens ~filename tokens)

let program_recovering ~filename source =
  match
    Error.protect (point filename) (fun () ->
        let tokens, lex_errors = Lexer.lex_recovering ~filename source in
        (* A program that parses as a whole never goes through the chunk
           splitter: a [let ... in] chain that starts at column 1 would
           otherwise be cut in the middle and rejected. *)
        match parse_tokens ~filename tokens with
        | Result.Ok decls -> Result.Ok (decls, take_errors lex_errors)
        | Result.Error _ ->
            let decls, syntax_errors =
              List.fold_left
                (fun (decls, errs) segment ->
                  if List.length errs >= max_errors then (decls, errs)
                  else
                    match parse_tokens ~filename segment with
                    | Result.Ok more -> (decls @ more, errs)
                    | Result.Error err -> (decls, errs @ [ err ]))
                ([], []) (segments tokens)
            in
            Result.Ok (decls, take_errors (lex_errors @ syntax_errors)))
  with
  | Result.Ok result -> result
  | Result.Error err -> ([], [ err ])

let expr ~filename source =
  Error.protect (point filename) (fun () ->
      match Lexer.lex ~filename source with
      | Result.Error err -> Result.Error err
      | Result.Ok tokens ->
          let startp =
            match tokens with
            | tok :: _ -> position_of tok.Lexer.loc ~start:true
            | [] -> position_of (point filename) ~start:true
          in
          run (Parser.Incremental.sole_expr startp) ~filename tokens)
