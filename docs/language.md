# MiniML language reference

Source files use the `.mml` suffix and UTF-8. A line may end in `\n` or `\r\n`.
Columns count Unicode code points, starting at 1. The end column of a span is
exclusive. Every example below was run with `minml run`; the output shown is
the real output.

Part 1 describes the base language. Part 2 describes each feature added after
the baseline, with its syntax, typing rules, an example, and example errors.
Part 3 lists what is not in this tree.

# Part 1. The base language

## Names

A name that starts with a lowercase letter is a value or a record field. A
name that starts with an uppercase letter is a constructor. A type variable
is a quote and a lowercase name, as in `'a`. Digits and `_` may follow the
first character. `not`, `int`, `bool`, and `unit` are ordinary names. `true`
and `false` are boolean literals. `mod` is an operator. Field names are
globally unique across the program, the same way constructors are.

Comments are `(* ... *)` and may be nested.

## Programs

A file is a sequence of declarations. Two declarations that would otherwise
stick together as one expression are separated with `;;`. A `let` without
`;;` before the next phrase treats that phrase as part of its body, and
juxtaposition is application, so this is one expression:

```text
let n = 1
n + 2
```

Write `let n = 1;;` and then `n + 2`.

```text
decl ::= let [rec] binding {and binding}
       | type typedef {and typedef}
       | expr
typedef ::= [tyvars] Ident = type_body
type_body ::= constructor {| constructor}
            | { field : type {; field : type} [;] }
```

`let f x y = e` binds `f` to a function of `x` and `y`. The parameters are
names, not patterns. `let fst (x, _) = x` is not legal; match on the pair
inside the body.

A constructor is `Name` or `Name of type {* type}`. Several types after `of`
are one tuple argument. The first constructor is not written with a leading
`|`.

```text
type 'a tree = Leaf | Node of 'a tree * 'a * 'a tree
type ('a, 'b) pair = Pair of 'a * 'b
```

Type arguments are written after the argument and before the name: `int list`.
A type with more than one parameter is written `('a, 'b) pair` in its
declaration. A type expression cannot apply a two-parameter type, so `pair`
can be declared and its constructor used, but it cannot be named inside
another type (see Part 3).

## Expressions

From tightest to loosest: field access (`.`) and dereference (`!`),
application, `* / mod`, `+ -`, comparisons (`= <> < <= > >=`), `&&`, `||`,
the comma, assignment (`:=`), then `if` / `fun` / `let` / `match`, then
sequence (`;`). Application and the arithmetic operators associate to the
left. Field access associates to the left (`p.x.y`). `:=` and `;` associate
to the right. `->` in types associates to the right. Unary minus is `-1` and
`-x`. Semicolons separate record fields and also sequence expressions; `;;`
ends a top-level phrase and is a different token.

```text
if e then e else e
fun x y -> e
let [rec] binding {and binding} in e
match e with [|] pattern -> e {| pattern -> e}
(e, e, ...)
()
```

A bar after a `match` arm belongs to the nearest `match`. Parentheses select
an outer one.

`&&` and `||` evaluate the right operand only when the left one does not
decide the result.

`<`, `<=`, `>`, and `>=` compare two integers. `=` and `<>` compare any two
values of the same type structurally: constructors compare by name and
argument, a record field by field, a reference by its contents. Two functions
are not comparable (see Part 3).

## Patterns

```text
_ | name | integer | true | false
| Name | Name pattern
| (pattern, pattern, ...)
```

A variable may occur once in a pattern. `_` and a variable match any value.
Constructor patterns use the constructor's declared arity.

## Types

The built-in types are `int`, `bool`, `unit`, `a -> b`, and `a * b`. A user
type may be parametric and recursive. The checker infers a principal type.
No annotation syntax is required, and none is accepted.

Unification binds type variables destructively and runs the occurs check, so
`fun x -> x x` is rejected. `let` generalizes by levels (the exact rule is in
Part 2, "The value restriction"). Each use of a polymorphic name gets fresh
type variables. `let rec` gives the name a monomorphic type while the body is
checked, then generalizes. Every arm of a `match` shares the scrutinee type
and the result type.

A program is rejected when a name, constructor, field, or type is unbound, a
type constructor has the wrong number of arguments, a constructor or field
name is repeated, a pattern binds a variable twice, or unification fails.

Printed type variables are `'a`, `'b`, `'c`, in the order the printer first
meets them, left to right.

## The prelude

`run`, `check`, and the REPL load `src/prelude.mml` first. It defines

- `'a list` as `Nil | Cons of 'a * 'a list`
- `'a option` as `None | Some of 'a`
- `map`, `filter`, `fold_left`, `fold_right`, `length`, `append`, `rev`
- `fst`, `snd`, `not`

`print_int : int -> unit` and `print_bool : bool -> unit` are built-ins.
They write the value and return `()`. The REPL then prints that `()`, so
`print_int 42;;` shows `42` followed by `()`. `ref`, `!`, and `:=` are also
built in (Part 2).

A library call such as `Infer.program` does not load the prelude unless the
caller passes the prelude and asks for the built-ins. That keeps a test free
to declare its own `'a list`.

## Evaluation

Evaluation is call-by-value, left to right. A function is a closure. `let rec`
builds recursive closures. The body of a function, either branch of `if`, the
chosen `match` arm, and the body of `let` run in tail position, so a long
tail-recursive loop does not grow the stack. Both backends (Part 2) keep this
property: a ten-million-step loop runs in constant stack.

Integers are 63-bit OCaml integers; the range is -4611686018427387904 to
4611686018427387903, and a literal outside it is a lex error. Division or
`mod` by zero is a located runtime error. A match that fails at run time
raises `Match_failure` at the `match`. Applying a non-function, or using a
constructor with the wrong arity, is reported as an internal error: those
states mean the type checker accepted a program it should have rejected.

A non-exhaustive match is a warning, and the warning includes one concrete
missing pattern. With `--strict` that warning is an error and the program is
not evaluated. A redundant arm is a warning either way.

Input nested about 10,000 expressions deep is accepted when the parser and
checker can handle it. If the OCaml stack overflows, the library reports
"Nesting too deep" instead of an uncaught exception. The VM has its own call
depth limit of 1,000,000 non-tail frames; deeper recursion is the located
error "Stack overflow". The interpreter has no such counter: unbounded
non-tail recursion runs until the OCaml stack is exhausted, which takes tens
of seconds and gigabytes of memory.

```text
type 'a tree = Leaf | Node of 'a tree * 'a * 'a tree;;
let rec depth t = match t with Node (l, _, Leaf) -> 1 + depth l;;
depth Leaf
```

```text
Warning: Non-exhaustive match at nonexh.mml, line 2, characters 19-64
  2 | let rec depth t = match t with Node (l, _, Leaf) -> 1 + depth l;;
                        ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  This pattern-match is not exhaustive.
  Missing pattern: Leaf
Error: Match failure at nonexh.mml, line 2, characters 19-64
  ...
  Match failure.
```

## Errors

An error names the file, the line, and a column range, reprints the source
line, and underlines the span. A type mismatch states the actual type and the
expected type. An unbound name is followed by "Did you mean ...?" when a
known name is within a small edit distance. Errors and warnings go to stderr;
results go to stdout; the exit status is 1 after any error and 2 for a bad
command line.

```text
Error: Division by zero at div.mml, line 1, characters 14-15
  1 | let f x = 10 / x;;
                   ^
  Division by zero.
```

# Part 2. Features added after the baseline

## Records

**Syntax.**

```text
type_body   ::= ... | { field : type {; field : type} [;] }
expr        ::= ... | { field = e {; field = e} [;] }      construction
              | { projection with field = e {; ...} [;] }  functional update
              | projection . field                         access
```

A record type is written with braces; the `{` after `=` selects a record
rather than a variant. A record type may take parameters
(`type 'a box = { value : 'a; label : int }`). Field names are globally
unique, like constructors, so `p.x` needs no type annotation.

**Typing, in words.**

- Construction must give every field of the record type, once each, in any
  order. The checker looks the first field up to learn the record type,
  instantiates its parameters freshly, and checks every field against the
  instantiated field type.
- Access `e.f` requires `e` to be the record type that owns `f` and has the
  type of that field. A field name binds tighter than application, so
  `g p.x` means `g (p.x)`.
- Update `{ b with f = e }` has the same type as `b`; the new value must have
  the field's type. The base must be a projection-level expression, so
  parenthesize a compound base.
- A record is a value, so a `let` that binds one may generalize.

**Evaluation.** Fields are stored in declaration order and printed as
`{ x = 1; y = 2 }`.

```text
type point = { x : int; y : int };;
let origin = { x = 0; y = 0 };;
let move p dx = { p with x = p.x + dx };;
(move origin 3, (move origin 3).x, origin.y)
```

```text
({ x = 3; y = 0 }, 3, 0)
```

A parametric record keeps its parameter:

```text
type 'a box = { value : 'a; label : int };;
let b = { label = 1; value = true };;
(b.value, { b with label = 9 })
```

```text
(true, { value = true; label = 9 })
```

**Errors.**

```text
Error: Missing field at rec_err1.mml, line 2, characters 9-18
  2 | let p = { x = 1 };;
              ^^^^^^^^^
  Field y is missing from this record.

Error: Unbound field at rec_err2.mml, line 3, characters 3-4
  3 | p.z
        ^
  Unbound field z
  Did you mean x?

Error: Type mismatch at rec_err3.mml, line 2, characters 22-26
  2 | let p = { x = 1; y = true };;
                           ^^^^
  This expression has type bool
  but an expression of type int was expected
```

Two other errors: a field that is given twice (`Field x is defined more than
once.`) and a field of another record type in a construction (`Field z does
not belong to record type p.`). Declaring the same field name in two record
types is the same "defined more than once" error. Record patterns and mutable fields are
not supported.

## References, assignment, and sequences

**Syntax.**

```text
ref e          create a cell
!e             read the cell
e := e         write the cell (right associative)
e; e           sequence (right associative, loosest)
```

`ref` is a built-in type constructor of arity one (`int ref`) and a built-in
value of type `'a -> 'a ref`. Users cannot redefine the type name `ref`.

**Typing, in words.** `ref e : t ref` when `e : t`. `!r : t` when `r : t ref`.
`r := e : unit` when `r : t ref` and `e : t`. A sequence `e1; e2` has the type
of `e2`. If `e1` does not have type `unit` the checker emits a warning
(not an error), because the value is discarded.

**Evaluation.** A cell is a mutable box. Cells compare by their contents
(`ref 1 = ref 1` is true) and print as `ref 3`.

```text
let counter =
  let c = ref 0 in
  fun u -> (c := !c + 1; !c);;
(counter (), counter (), counter ())
```

```text
(1, 2, 3)
```

**Errors and warnings.**

```text
Error: Type mismatch at ref_err1.mml, line 2, characters 6-10
  2 | r := true
           ^^^^
  This expression has type bool
  but an expression of type int was expected

Error: Type mismatch at ref_err2.mml, line 2, characters 1-2
  2 | r + 1
      ^
  This expression has type int ref
  but an expression of type int was expected

Warning: Non-unit sequence at ref_warn.mml, line 2, characters 10-15
  2 | (r := 1; 2 + 3 ; !r)
               ^^^^^
  This expression should have type unit.
  Its value is discarded by the sequence.
```

## The value restriction

`let` generalizes only when the right-hand side is a syntactic value: a
literal, a variable, a `fun`, or a constructor / tuple / record whose parts
are all values. `let f x = e` counts as a value (it is a function). Anything
else, including `ref Nil` and every application, is not generalized: its type
variables stay monomorphic ("weak") and are printed with an underscore,
`'_a`. A later use fixes the weak variable. `let rec` of a function still
generalizes. A variable bound by `fun` or by a parameter is never
generalized. This is what keeps references sound: without it a cell created
as `'a list ref` could be written with an `int list` and read as a
`bool list`.

```text
minml> let r = ref Nil;;
minml> :type r
'_a list ref
```

## Mutually recursive types

**Syntax.** `type t1 = ... and t2 = ...` declares several types at once; the
members may be variants, records, or both, with their own parameters.

**Typing, in words.** The checker registers every type name and its arity in
the group first, then checks constructor and field types. So each member may
mention every other member, and itself. A duplicate type name in one group, an
unbound type, or a wrong arity is an error. Exhaustiveness checking sees
every constructor of every member of the group.

```text
type 'a tree = Leaf | Node of 'a * 'a forest
and 'a forest = Empty | Trees of 'a tree * 'a forest;;
let rec size_t t = match t with Leaf -> 0 | Node (_, f) -> 1 + size_f f
and size_f f = match f with Empty -> 0 | Trees (t, r) -> size_t t + size_f r;;
size_t (Node (1, Trees (Node (2, Empty), Empty)))
```

```text
2
```

```text
type a = A of b
and b = B of c;;
```

```text
Error: Unbound type at mut_err.mml, line 2, characters 14-15
  2 | and b = B of c;;
                   ^
  Unbound type c
  Did you mean a?
```

## Syntax error messages and recovery

A syntax error is reported with a message chosen from the parser state that
failed, not a generic "syntax error". The command line recovers: it splits
the program at top-level boundaries (`let` or `type` at column 1, or just
after `;;`), parses each chunk, and reports up to 20 errors in one run.
Illegal characters are reported and skipped. If any syntax error remains,
type-checking is skipped and the exit status is 1. A file that parses as a
whole is never split, so a `let ... in` chain that starts at column 1 is fine.
When the file does have an error, though, a nested `let` or `type` at column 1
counts as a boundary, and the first error reported may be spurious.

```text
let a = 1 +;;
let b = 2;;
let c = (3;;
b
```

```text
Error: Syntax error at syn_err.mml, line 1, characters 12-14
  1 | let a = 1 +;;
                 ^^
  Expected an expression.
Error: Syntax error at syn_err.mml, line 3, characters 11-13
  3 | let c = (3;;
                ^^
  Expected `)` to close the parenthesis.
```

## Colored diagnostics

Diagnostics use ANSI color on stderr when it is a terminal
(`--color=auto`, the default), unless `NO_COLOR` is set. `--color=always`
and `--color=never` override that. Only the renderer knows about color; the
structured error does not.

## Running programs: backends, the optimizer, and dumps

The same typed program can run on two backends. They must agree on output,
exit status, and error location; `test/regression.ml` and `test/differential.ml`
check that on four configurations.

| Flag | Meaning |
| --- | --- |
| `--backend=interpreter` (default) | Walk the AST. |
| `--backend=vm` | Compile to bytecode and run the stack VM. |
| `--opt` | Lower to Core, constant-fold, remove dead `let`s, inline small non-recursive calls (at most 5 rounds), lift back, then run on the chosen backend. |
| `--dump-ast` | Print each phrase (fully parenthesized) before its value. |
| `--dump-types` | Print the type of each top-level expression. |
| `--dump-core` | Print the Core program (after `--opt`, if given), prelude included. |
| `--dump-bytecode` | Print the VM instructions, prelude included. |

`--opt` never changes the meaning of a program, including which error is
raised and where.

```text
$ minml run --backend=vm --dump-bytecode sw.mml     # match 2 with 1 -> 10 | 2 -> 20 | _ -> 0
 ...
 457  LOAD 13
 458  SWITCH_INT [1->0,2->3] default=6
 459  POP
 460  CONST_INT 10
 ...
20
```

## REPL editing

When stdin is a terminal, the REPL uses `linenoise`: arrow keys edit the line,
up and down walk the history, and the history is kept in `~/.minml_history`.
Piped input uses plain line reading. `:type e`, `:env`, `:load file`, and
`:quit` are REPL commands.

## Language server and editor

`minml lsp` speaks the Language Server Protocol over stdin/stdout (JSON-RPC
with `Content-Length` framing). It supports full-document sync, publishes
diagnostics (lexical, syntax, type, and pattern errors as severity 1;
warnings as severity 2) whenever a document opens or changes, clears them on
close, and answers `textDocument/hover` with the type of the smallest
expression under the cursor. The VS Code extension in `editors/vscode`
starts it; its `minml.serverPath` setting names the executable.

```text
{"jsonrpc":"2.0","method":"textDocument/publishDiagnostics","params":{"uri":"file:///t.mml",
 "diagnostics":[{"range":{"start":{"line":1,"character":12},"end":{"line":1,"character":16}},
 "severity":1,"source":"minml",
 "message":"Type mismatch This expression has type bool but an expression of type int was expected"}]}}
```

Hover shows the type only while the document type-checks: a document with a
type error has diagnostics but no hover types.

# Part 3. What is not here

These are not in the language, and a program that uses them is rejected.

- **Strings and characters, guards (`when`), or-patterns and as-patterns, and
  type annotations.** Each was built on its own branch from the baseline and
  set aside in a git stash (`git stash list`); none was merged into this tree.
  The VM has reserved string and character instructions that the compiler
  never emits.
- **Decision trees.** Matches are checked by one usefulness procedure and run
  as a test-by-test chain. The VM uses a single-column switch when every arm
  is a constructor, integer, or boolean (see the architecture notes).
- **Record patterns, mutable record fields, and a module system.**
- **Applying a multi-parameter type inside a type expression.** `type ('a,
  'b) pair = P of 'a * 'b` is fine; writing `(int, bool) pair` in another
  type is a syntax error.
- **Function equality is not rejected by the type checker.** `=` accepts any
  two values of one type, so comparing two functions type-checks and fails at
  run time with a located internal error that says "a primitive was used at
  the wrong type":

```text
Error: Internal error at eq_err.mml, line 1, characters 14-15
  1 | (fun x -> x) = (fun x -> x)
                   ^
  This is a type-checker bug: a primitive was used at the wrong type.
```

  The message blames the checker, which is misleading; see "What I would
  change" in `design.md`.
