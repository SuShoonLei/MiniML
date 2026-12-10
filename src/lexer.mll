{
  open Lexing
  open Error

  (** The shape of one token. The interface documents each constructor. *)
  type token_desc =
    | Int of int
    | Bool of bool
    | Ident of string
    | Constr of string
    | Tyvar of string
    | Let
    | Rec
    | In
    | Fun
    | If
    | Then
    | Else
    | Match
    | With
    | Type
    | Of
    | And
    | Mod
    | Plus
    | Minus
    | Star
    | Slash
    | Eq
    | Ne
    | Lt
    | Le
    | Gt
    | Ge
    | And_op
    | Or_op
    | Arrow
    | Comma
    | Semi
    | Semi_semi
    | Dot
    | Colon
    | Colon_eq
    | Bang
    | Lbrace
    | Rbrace
    | Lparen
    | Rparen
    | Bar
    | Underscore
    | Eof

  (** A token and the span of its text. *)
  type token = {
    desc : token_desc;
    loc : Syntax.location;
  }

  (** The next step of a scan: one token, a skippable lexical error, or a fatal
      lexical error. *)
  type step =
    | Next of token
    | Skip of Error.t
    | Stop of Error.t

  let classify = function
    | "let" -> Let
    | "rec" -> Rec
    | "in" -> In
    | "fun" -> Fun
    | "if" -> If
    | "then" -> Then
    | "else" -> Else
    | "match" -> Match
    | "with" -> With
    | "type" -> Type
    | "of" -> Of
    | "true" -> Bool true
    | "false" -> Bool false
    | "and" -> And
    | "mod" -> Mod
    | name -> Ident name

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

  (** 1-based code-point column of [pos] in [source]. *)
  let column source (pos : position) =
    let bol = pos.pos_bol in
    let cnum = pos.pos_cnum in
    let n = String.length source in
    if bol < 0 || cnum < bol || bol > n || cnum > n then 1
    else utf8_length (String.sub source bol (cnum - bol)) + 1

  let span source (start_p : position) (end_p : position) : Syntax.location =
    {
      file = start_p.pos_fname;
      start_line = start_p.pos_lnum;
      start_col = column source start_p;
      end_line = end_p.pos_lnum;
      end_col = column source end_p;
    }

  let here source lexbuf = span source (lexeme_start_p lexbuf) (lexeme_end_p lexbuf)

  let emit source lexbuf desc = Next { desc; loc = here source lexbuf }
}

let digit = ['0'-'9']
let letter = ['a'-'z' 'A'-'Z']
let ident_char = letter | digit | '_'
let cont = ['\x80'-'\xBF']

rule token source = parse
  | [' ' '\t']+ { token source lexbuf }
  | '\n' | "\r\n" | '\r'
      { new_line lexbuf; token source lexbuf }
  | "(*"
      {
        let start_p = lexeme_start_p lexbuf in
        comment source 1 start_p lexbuf
      }
  | digit+
      {
        let text = lexeme lexbuf in
        match int_of_string_opt text with
        | Some n -> emit source lexbuf (Int n)
        | None -> Stop (make (Invalid_integer text) (here source lexbuf))
      }
  | '\'' ['a'-'z'] ident_char* { emit source lexbuf (Tyvar (lexeme lexbuf)) }
  | ['a'-'z'] ident_char* { emit source lexbuf (classify (lexeme lexbuf)) }
  | ['A'-'Z'] ident_char* { emit source lexbuf (Constr (lexeme lexbuf)) }
  | "&&" { emit source lexbuf And_op }
  | "||" { emit source lexbuf Or_op }
  | "<>" { emit source lexbuf Ne }
  | "<=" { emit source lexbuf Le }
  | ">=" { emit source lexbuf Ge }
  | "->" { emit source lexbuf Arrow }
  | ":=" { emit source lexbuf Colon_eq }
  | ";;" { emit source lexbuf Semi_semi }
  | ';' { emit source lexbuf Semi }
  | '.' { emit source lexbuf Dot }
  | '!' { emit source lexbuf Bang }
  | ':' { emit source lexbuf Colon }
  | '+' { emit source lexbuf Plus }
  | '-' { emit source lexbuf Minus }
  | '*' { emit source lexbuf Star }
  | '/' { emit source lexbuf Slash }
  | '=' { emit source lexbuf Eq }
  | '<' { emit source lexbuf Lt }
  | '>' { emit source lexbuf Gt }
  | ',' { emit source lexbuf Comma }
  | '{' { emit source lexbuf Lbrace }
  | '}' { emit source lexbuf Rbrace }
  | '(' { emit source lexbuf Lparen }
  | ')' { emit source lexbuf Rparen }
  | '|' { emit source lexbuf Bar }
  | '_' { emit source lexbuf Underscore }
  | ( ['\xC2'-'\xDF'] cont
    | ['\xE0'-'\xEF'] cont cont
    | ['\xF0'-'\xF4'] cont cont cont
    | _ )
      { Skip (make (Invalid_character (lexeme lexbuf)) (here source lexbuf)) }
  | eof { emit source lexbuf Eof }

and comment source depth start_p = parse
  | "(*" { comment source (depth + 1) start_p lexbuf }
  | "*)"
      {
        if depth = 1 then token source lexbuf
        else comment source (depth - 1) start_p lexbuf
      }
  | '\n' | "\r\n" | '\r'
      { new_line lexbuf; comment source depth start_p lexbuf }
  | eof
      {
        Stop
          (make Unterminated_comment
             (span source start_p (lexeme_end_p lexbuf)))
      }
  | _ { comment source depth start_p lexbuf }

{
  let origin filename =
    {
      Syntax.file = filename;
      start_line = 1;
      start_col = 1;
      end_line = 1;
      end_col = 1;
    }

  let run_scan ~filename source ~recover errors =
    let lexbuf = from_string source in
    let pos = lexbuf.lex_curr_p in
    lexbuf.lex_curr_p <- { pos with pos_fname = filename };
    let rec loop acc =
      match token source lexbuf with
      | Stop err -> Result.Error err
      | Skip err ->
          if recover then (
            errors := err :: !errors;
            loop acc)
          else Result.Error err
      | Next ({ desc = Eof; _ } as tok) -> Result.Ok (List.rev (tok :: acc))
      | Next tok -> loop (tok :: acc)
    in
    loop []

  let lex ~filename source =
    protect (origin filename) (fun () ->
        run_scan ~filename source ~recover:false (ref []))

  (** Like [lex], but an illegal character is recorded and skipped so scanning
      continues. Other lexical errors still stop the scan and are included in
      the returned error list. *)
  let lex_recovering ~filename source =
    let errors = ref [] in
    match
      protect (origin filename) (fun () ->
          run_scan ~filename source ~recover:true errors)
    with
    | Result.Ok tokens -> (tokens, List.rev !errors)
    | Result.Error err ->
        let eof =
          {
            desc = Eof;
            loc =
              {
                Syntax.file = filename;
                start_line = err.loc.end_line;
                start_col = err.loc.end_col;
                end_line = err.loc.end_line;
                end_col = err.loc.end_col;
              };
          }
        in
        ([ eof ], List.rev (err :: !errors))
}
