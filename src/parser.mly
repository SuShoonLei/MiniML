%{
  open Syntax

  let loc start_p end_p =
    {
      file = start_p.Lexing.pos_fname;
      start_line = start_p.Lexing.pos_lnum;
      start_col = start_p.Lexing.pos_cnum - start_p.Lexing.pos_bol;
      end_line = end_p.Lexing.pos_lnum;
      end_col = end_p.Lexing.pos_cnum - end_p.Lexing.pos_bol;
    }

  let at start_p end_p value = { loc = loc start_p end_p; value }

  let ident_at start_p end_p name = at start_p end_p name

  let tyvar_name raw =
    let n = String.length raw in
    if n > 0 && raw.[0] = '\'' then String.sub raw 1 (n - 1) else raw

  let binop start_p end_p desc = at start_p end_p desc

  let unop start_p end_p = at start_p end_p Neg

  (** [Cons x] is one constructor application. Further arguments stay calls. *)
  let mk_app start_p end_p func arg =
    match func.value with
    | EConstr (name, None) -> at start_p end_p (EConstr (name, Some arg))
    | _ -> at start_p end_p (EApp (func, arg))

  let mk_binop start_p end_p left op right =
    at start_p end_p (EBinop (left, op, right))

  let type_leaf start_p end_p name =
    let id = ident_at start_p end_p name in
    match name with
    | "int" -> at start_p end_p TInt
    | "bool" -> at start_p end_p TBool
    | "unit" -> at start_p end_p TUnit
    | _ -> at start_p end_p (TConstr ([], id))

  let type_app start_p end_p arg name_s name_e name =
    let id = ident_at name_s name_e name in
    at start_p end_p (TConstr ([ arg ], id))
%}

(* Precedence, lowest first. A later line binds tighter.
   Every declaration below is what chooses the shift or the reduce in a
   conflict. Declarations that resolved nothing have been left out. *)

(* After one match arm, [|] can end that list or add another arm.
   Shifting [|] gives the arm to the nearest match. Sequence [;] lives inside
   [expression], so [A -> a; b | B -> c] keeps [a; b] in one arm. *)
%nonassoc MATCH_END
%nonassoc BAR

(* A finished infix expression can become a tuple component, or [+] and the
   other operators can continue it. The component sits below every operator,
   so [1 + 2, 3] is [(1 + 2), 3]. *)
%nonassoc BELOW_OP

(* [||] is looser than [&&]. Both associate to the left. A comparison does
   not associate, so [1 < 2 < 3] is a syntax error. [+ -] associate to the
   left and are looser than [* / mod], which also associate to the left. *)
%left OR_OP
%left AND_OP
%nonassoc EQ NE LT LE GT GE
%left PLUS MINUS
%left STAR SLASH MOD

(* The same [-] token is prefix or infix. Prefix binds tighter than every
   infix operator: [-1 + 2] is [(-1) + 2] and [1 * -2] is [1 * (-2)]. *)
%nonassoc UMINUS

(* After [f a], another atom can be one more argument. Shifting it makes
   [f a b] into [(f a) b]. *)
%nonassoc BELOW_APP

(* In [of int -> int], the argument can end at [int] or [->] can continue
   it. Shifting [->] keeps one arrow argument. [%right] makes
   [a -> b -> c] into [a -> (b -> c)]. *)
%nonassoc TYPE_ATOM
%right ARROW

(* These tokens are the arguments an application shifts. [BANG] starts [!e]. *)
%nonassoc IDENT CONSTR INT BOOL LPAREN LBRACE BANG

%token <int> INT
%token <bool> BOOL
%token <string> IDENT CONSTR TYVAR
%token LET REC IN FUN IF THEN ELSE MATCH WITH TYPE OF AND
%token MOD PLUS MINUS STAR SLASH
%token EQ NE LT LE GT GE
%token AND_OP OR_OP
%token ARROW COMMA SEMI SEMI_SEMI DOT COLON COLON_EQ BANG
%token LBRACE RBRACE LPAREN RPAREN BAR UNDERSCORE EOF

%start <Syntax.program> program
%start <Syntax.expr> sole_expr

%%

program:
  | EOF { [] }
  | declaration end_of_decl { $1 :: $2 }

end_of_decl:
  | EOF { [] }
  | SEMI_SEMI after_semi { $2 }
  | declaration end_of_decl { $1 :: $2 }

after_semi:
  | EOF { [] }
  | declaration end_of_decl { $1 :: $2 }

declaration:
  | LET bindings { at $startpos $endpos (DLet $2) }
  | LET REC bindings { at $startpos $endpos (DLet_rec $3) }
  | TYPE type_def type_defs_and
      { at $startpos $endpos (DType ($2 :: $3)) }
  | expression { at $startpos $endpos (DExpr $1) }

type_def:
  | type_params IDENT EQ type_body
      {
        {
          loc = loc $startpos $endpos;
          params = $1;
          name = ident_at $startpos($2) $endpos($2) $2;
          body = $4;
        }
      }

type_defs_and:
  | { [] }
  | AND type_def type_defs_and { $2 :: $3 }

type_body:
  | constructors { Variant $1 }
  | LBRACE field_decls RBRACE { Record $2 }

type_params:
  | { [] }
  | TYVAR { [ ident_at $startpos $endpos (tyvar_name $1) ] }
  | LPAREN tyvar_list RPAREN { $2 }

tyvar_list:
  | TYVAR { [ ident_at $startpos $endpos (tyvar_name $1) ] }
  | TYVAR COMMA tyvar_list
      { ident_at $startpos($1) $endpos($1) (tyvar_name $1) :: $3 }

constructors:
  | constructor { [ $1 ] }
  | constructor BAR constructors { $1 :: $3 }

constructor:
  | CONSTR
      {
        let name = ident_at $startpos $endpos $1 in
        { loc = loc $startpos $endpos; name; args = [] }
      }
  | CONSTR OF arg_list
      {
        let name = ident_at $startpos($1) $endpos($1) $1 in
        { loc = loc $startpos $endpos; name; args = $3 }
      }

field_decls:
  | field_decl { [ $1 ] }
  | field_decl SEMI { [ $1 ] }
  | field_decl SEMI field_decls { $1 :: $3 }

field_decl:
  | IDENT COLON typ
      {
        {
          loc = loc $startpos $endpos;
          name = ident_at $startpos($1) $endpos($1) $1;
          ty = $3;
        }
      }

(* A star in [of] separates arguments. Each argument may be an arrow.
   Parentheses hold a full type, so [of (int * bool)] is one tuple argument. *)
arg_list:
  | arg { [ $1 ] }
  | arg STAR arg_list { $1 :: $3 }

arg:
  | postfix ARROW arg { at $startpos $endpos (TArrow ($1, $3)) }
  | postfix %prec TYPE_ATOM { $1 }

postfix:
  | IDENT { type_leaf $startpos $endpos $1 }
  | TYVAR { at $startpos $endpos (TVar (tyvar_name $1)) }
  | postfix IDENT
      { type_app $startpos $endpos $1 $startpos($2) $endpos($2) $2 }
  | LPAREN typ RPAREN { { $2 with loc = loc $startpos $endpos } }

typ:
  | postfix { $1 }
  | postfix STAR typ_tail { at $startpos $endpos (TTuple ($1 :: $3)) }
  | typ ARROW typ { at $startpos $endpos (TArrow ($1, $3)) }

typ_tail:
  | postfix { [ $1 ] }
  | postfix STAR typ_tail { $1 :: $3 }

bindings:
  | binding { [ $1 ] }
  | binding AND bindings { $1 :: $3 }

binding:
  | IDENT params EQ expression
      {
        {
          loc = loc $startpos $endpos;
          name = ident_at $startpos($1) $endpos($1) $1;
          params = $2;
          body = $4;
        }
      }

params:
  | { [] }
  | IDENT params { ident_at $startpos($1) $endpos($1) $1 :: $2 }

idents:
  | IDENT { [ ident_at $startpos $endpos $1 ] }
  | IDENT idents { ident_at $startpos($1) $endpos($1) $1 :: $2 }

sole_expr:
  | expression EOF { $1 }

expression:
  | LET bindings IN expression
      { at $startpos $endpos (ELet ($2, $4)) }
  | LET REC bindings IN expression
      { at $startpos $endpos (ELet_rec ($3, $5)) }
  | FUN idents ARROW expression
      { at $startpos $endpos (EFun ($2, $4)) }
  | IF expression THEN expression ELSE expression
      { at $startpos $endpos (EIf ($2, $4, $6)) }
  | MATCH expression WITH BAR arms
      { at $startpos $endpos (EMatch ($2, $5)) }
  | MATCH expression WITH arms
      { at $startpos $endpos (EMatch ($2, $4)) }
  | seq { $1 }

(* [seq] and [assign] sit above [tuple]. Record field RHS uses [assign], so
   [{ x = 1; y = 2 }] cannot swallow [1; y] as a sequence. *)
(* The left side stays below [;] ([assign]); the right side is a full
   [expression], so [1; match e with ...] and [a; b; c] both work, and a match
   arm body can include [;]. *)
seq:
  | assign SEMI expression { at $startpos $endpos (ESeq ($1, $3)) }
  | assign { $1 }

assign:
  | tuple COLON_EQ assign
      {
        mk_binop $startpos $endpos $1
          (binop $startpos($2) $endpos($2) Assign)
          $3
      }
  | tuple { $1 }

arms:
  | arm %prec MATCH_END { [ $1 ] }
  | arm BAR arms { $1 :: $3 }

arm:
  | pattern ARROW expression
      { { loc = loc $startpos $endpos; pattern = $1; body = $3 } }

tuple:
  | op %prec BELOW_OP { $1 }
  | op COMMA tuple_tail { at $startpos $endpos (ETuple ($1 :: $3)) }

tuple_tail:
  | op %prec BELOW_OP { [ $1 ] }
  | op COMMA tuple_tail { $1 :: $3 }

op:
  | op OR_OP op
      { mk_binop $startpos $endpos $1 (binop $startpos($2) $endpos($2) Or) $3 }
  | op AND_OP op
      { mk_binop $startpos $endpos $1 (binop $startpos($2) $endpos($2) And) $3 }
  | op EQ op
      { mk_binop $startpos $endpos $1 (binop $startpos($2) $endpos($2) Eq) $3 }
  | op NE op
      { mk_binop $startpos $endpos $1 (binop $startpos($2) $endpos($2) Ne) $3 }
  | op LT op
      { mk_binop $startpos $endpos $1 (binop $startpos($2) $endpos($2) Lt) $3 }
  | op LE op
      { mk_binop $startpos $endpos $1 (binop $startpos($2) $endpos($2) Le) $3 }
  | op GT op
      { mk_binop $startpos $endpos $1 (binop $startpos($2) $endpos($2) Gt) $3 }
  | op GE op
      { mk_binop $startpos $endpos $1 (binop $startpos($2) $endpos($2) Ge) $3 }
  | op PLUS op
      { mk_binop $startpos $endpos $1 (binop $startpos($2) $endpos($2) Add) $3 }
  | op MINUS op
      { mk_binop $startpos $endpos $1 (binop $startpos($2) $endpos($2) Sub) $3 }
  | op STAR op
      { mk_binop $startpos $endpos $1 (binop $startpos($2) $endpos($2) Mul) $3 }
  | op SLASH op
      { mk_binop $startpos $endpos $1 (binop $startpos($2) $endpos($2) Div) $3 }
  | op MOD op
      { mk_binop $startpos $endpos $1 (binop $startpos($2) $endpos($2) Mod) $3 }
  | MINUS op %prec UMINUS
      { at $startpos $endpos (EUnop (unop $startpos($1) $endpos($1), $2)) }
  | app %prec BELOW_APP { $1 }

app:
  | projection { $1 }
  | app projection { mk_app $startpos $endpos $1 $2 }

(* Field access and [!] bind tighter than application: [f p.x] is [f (p.x)],
   [f !r] is [f (!r)]. [!] wraps a field chain, so [!r.x] is [!(r.x)]. *)
projection:
  | BANG projection
      {
        at $startpos $endpos
          (EUnop (at $startpos($1) $endpos($1) Deref, $2))
      }
  | field_chain { $1 }

field_chain:
  | atom { $1 }
  | field_chain DOT IDENT
      {
        let name = ident_at $startpos($3) $endpos($3) $3 in
        at $startpos $endpos (EField ($1, name))
      }

atom:
  | INT { at $startpos $endpos (EInt $1) }
  | BOOL { at $startpos $endpos (EBool $1) }
  | IDENT { at $startpos $endpos (EVar $1) }
  | CONSTR
      {
        let name = ident_at $startpos $endpos $1 in
        at $startpos $endpos (EConstr (name, None))
      }
  | LPAREN RPAREN { at $startpos $endpos EUnit }
  | LPAREN expression RPAREN { { $2 with loc = loc $startpos $endpos } }
  | LBRACE field_binds RBRACE { at $startpos $endpos (ERecord $2) }
  (* Base is [projection], not a full expression, so [{ x = 1; y = 2 }] is
     not read as a comparison [x = 1] waiting for [with]. Parenthesize a
     compound base: [{ (f x) with y = 2 }]. *)
  | LBRACE projection WITH field_binds RBRACE
      { at $startpos $endpos (EUpdate ($2, $4)) }

field_binds:
  | field_bind { [ $1 ] }
  | field_bind SEMI { [ $1 ] }
  | field_bind SEMI field_binds { $1 :: $3 }

field_bind:
  | IDENT EQ assign
      {
        {
          loc = loc $startpos $endpos;
          name = ident_at $startpos($1) $endpos($1) $1;
          expr = $3;
        }
      }

pattern:
  | UNDERSCORE { at $startpos $endpos PWildcard }
  | IDENT { at $startpos $endpos (PVar $1) }
  | INT { at $startpos $endpos (PInt $1) }
  | BOOL { at $startpos $endpos (PBool $1) }
  | LPAREN pattern RPAREN { { $2 with loc = loc $startpos $endpos } }
  | LPAREN pattern COMMA pat_tail RPAREN
      { at $startpos $endpos (PTuple ($2 :: $4)) }
  | CONSTR
      {
        let name = ident_at $startpos $endpos $1 in
        at $startpos $endpos (PConstr (name, None))
      }
  | CONSTR pattern
      {
        let name = ident_at $startpos($1) $endpos($1) $1 in
        at $startpos $endpos (PConstr (name, Some $2))
      }

pat_tail:
  | pattern { [ $1 ] }
  | pattern COMMA pat_tail { $1 :: $3 }
