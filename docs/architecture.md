# Architecture

## The pipeline

```text
source (.mml)
  -> Lexer                    ocamllex; recovering mode skips illegal characters
  -> Parser                   Menhir table grammar, per-state error messages
       Parse.program            fails on the first syntax error
       Parse.program_recovering restarts after column-1 let/type or ;;
  -> AST (Syntax)             every node is a located value
  -> Infer.program            Hindley-Milner, levels, value restriction,
                              records, mutually recursive types
  -> Exhaustive.warnings      Maranget usefulness; one witness per match
       (type and syntax errors stop the pipeline here)
  -> [--opt]  Lower -> Core -> Optimize -> Lift (Core back to Syntax)
  -> backend, chosen by --backend
       Eval.program             call-by-value interpreter over the AST
       Compile -> Bytecode -> Vm  stack machine
  -> Pretty                   values, types, ASTs, Core, bytecode listings

Language server (separate entry point, same front end):
  minml lsp -> Minml_lsp.Rpc (framing) -> Minml_lsp.Server
            -> Parse.program_recovering + Infer.program + Exhaustive
            -> diagnostics and hover on stdout
```

A few things in this picture differ from a textbook compiler, on purpose:

- **There is no decision-tree stage.** `Exhaustive` decides exhaustiveness and
  redundancy with a usefulness test on a matrix, and nothing builds a tree.
  The interpreter tries arms in order. `Compile` emits a chain of tests per
  arm, except when every arm of a match is a constructor, an integer, or a
  boolean pattern (plus an optional wildcard last), in which case it emits one
  `SWITCH_CONSTR`, `SWITCH_INT`, or `SWITCH_BOOL`. Nested patterns fall back
  to the chain. The decision-tree stretch is not implemented.
- **Core is only the optimizer's IR.** The bytecode compiler reads `Syntax`,
  not Core. With `--opt`, `Lower` desugars to Core, `Optimize` rewrites it,
  and `Lift` turns it back into `Syntax`, so both backends are unchanged and
  need no knowledge of Core. Locations are carried through Core.
- **The type checker runs before everything else**, so the backends only see
  well-typed programs. Their "impossible state" checks report internal errors
  that say "type-checker bug".

`bin/main.ml` only parses the command line and prints the two streams.
`Session` loads the prelude, type-checks, picks the backend, and prints. The
library exposes `Parse.program`, `Infer.program`, and `Eval.program` so each
stage is tested on its own.

## Modules

| Module | Role |
| --- | --- |
| `Syntax` | AST. Every node is a `located` value. |
| `Error` | Structured errors and warnings (kind, location, payload), the caret renderer (optional ANSI color), and `protect`. |
| `Lexer` | Tokens. `lex` fails fast; `lex_recovering` reports illegal characters and skips them. |
| `Parser` / `Parse` / `Parser_messages` | Table Menhir grammar. `program` fails fast; `program_recovering` restarts after a top-level boundary and uses per-state messages from `src/parser.messages`. |
| `Pretty` | Parentheses around every compound node, so a print shows the parse. Also prints values and types. |
| `Types` | Union-find type cells, levels, weak variables, and the canonical printer. |
| `Unify` | Destructive unification with the occurs check. |
| `Infer` | Inference, generalization, variants, records, references, and pattern types. `program_hover` also returns a table of expression spans and types. |
| `Exhaustive` | Maranget usefulness. One witness, no decision tree. |
| `Eval` | The interpreter, including records, refs, `print_int`, and `print_bool`. |
| `Core` / `Lower` / `Optimize` | Desugared IR, Syntax to Core and back, constant folding, dead-`let` removal, inlining (`--opt`, `--dump-core`). |
| `Bytecode` / `Compile` / `Vm` | Flat instruction set, compiler from `Syntax`, stack VM (`--backend=vm`, `--dump-bytecode`). |
| `Prelude` | The text of `prelude.mml`, generated into `prelude.ml` by a Dune rule. |
| `Session` | `run`, `check`, the REPL, the flags, and `run_source` (used by tests and the benchmark). |
| `Minml_lsp.Pos` | Converts 1-based code-point columns to LSP's 0-based positions. It counts one UTF-16 unit per code point, which is right for ASCII and for any character below U+10000 and wrong after a character that needs a surrogate pair. |
| `Minml_lsp.Rpc` | `Content-Length` framing: read a message, write a message, skip junk before a header. |
| `Minml_lsp.Server` | `initialize`, `didOpen`, `didChange`, `didClose`, `hover`, `shutdown`, `exit`; one analysis per document change. |
| `editors/vscode` | Thin VS Code client: TextMate grammar, language configuration, and an `extension.js` that starts `minml lsp`. Not part of the dune build except for the tests that read its JSON. |

## Locations and errors

Lines and columns are 1-based. The lexer counts code points, and later stages
copy those spans onto AST nodes. An error is a record of kind, location, and
payload. The renderer turns that record into text. Nothing in the pipeline
raises `Not_found`, `Failure`, or `Match_failure` out to the user: the entry
points (`Lexer.lex`, `Parse.program`, `Parse.expr`, `Infer.expr`,
`Infer.program`, `Infer.environment`, `Eval.expr`, `Eval.exec`) run under
`Error.protect`. A stack overflow becomes "Nesting too deep". Any other
exception becomes an internal error that includes `Printexc.to_string`.
`Out_of_memory` is reraised. The VM never raises: a malformed chunk (a bad
jump target, a stack underflow, an empty location table) is an internal error
value, and a call depth over 1,000,000 frames is a located "Stack overflow".

## Parsing and recovery

The grammar is compiled with `--table`, so deep nesting uses a heap stack.
Syntax errors use a message per parser state, compiled from
`src/parser.messages` into `Parser_messages`; `dune test` fails when the file
is stale relative to the grammar. `program_recovering` first parses the whole
token stream; a program that parses is returned unchanged. Only when that
fails does it split the token
stream at boundaries (`let` or `type` at column 1, or after `;;`), parses each
chunk on its own, and collects up to 20 errors together with a partial AST of
the chunks that succeeded. Type-checking is skipped if any syntax error
remains.

## Types

Unification writes into the `link` field of a type variable. The occurs check
walks the type before binding. Generalization uses levels: a variable is
generic when its level is deeper than the `let` being generalized. Each use
instantiates a scheme with fresh variables. An oracle mode, used only by
tests, generalizes by scanning the environment, and a property test checks
that the two modes agree.

`let rec` inserts a monomorphic binding, checks the body, then generalizes.
A constructor is instantiated from its declaration at each use. A `type`/`and`
group registers every name and arity first, then checks constructors and
fields, so mutual recursion is allowed. Record fields are registered globally;
construction, access, and update look up a field to learn its record type and
instantiate that type freshly. The value restriction lowers levels (and marks
variables weak) for a non-value `let` so those variables are not quantified.
Every arm of a `match` shares the scrutinee type and the result type. After
inference, `Exhaustive.warnings` builds a pattern matrix from the constructors
in declaration order (including every constructor from a mutual group).

The type printer walks the left side of an arrow before the right side, so
the first variable it meets is `'a`.

## The Core IR and the optimizer

`Lower.program` rewrites `Syntax` into `Core`: multi-parameter functions become
nested one-parameter functions, every binder gets a unique id (`x/12`), and
constructors carry their tag. `Optimize.program` runs up to five rounds of
three rewrites: fold arithmetic, comparisons, and `if` on literals; drop
`let`s whose name is unused and whose right side cannot fail; inline small
non-recursive functions at call sites. A right side that can raise (division,
for example) is kept, so `--opt` cannot hide an error. `Lift` (`Lower.to_syntax`)
converts back, keeping the original locations.

## The bytecode and the VM

`Compile.program` turns the program into one `Bytecode.chunk`: an instruction
array, a parallel array of source locations, and the number of locals of the
top level. Functions are flat closures: `MAKE_CLOSURE entry frees locals`
copies the free variables at creation time, and a `let rec` group patches the
closure cells after all of them exist (`SET_FREE`). A call frame holds an
instruction pointer, the closure, and an array of locals. `TAIL_CALL` replaces
the current frame instead of pushing one, which keeps a ten-million-step loop
in constant space. Match compilation is described under the pipeline.

`Vm.run` is a loop over `code.(ip)` with a growable value stack and a list of
frames, with a separate depth counter for the 1,000,000-frame limit. Output
goes through a function argument so tests can capture it. Every runtime error
carries the location of the instruction that raised it, which is why a program
reports the same error position on both backends.

## Evaluation (the interpreter)

The interpreter is call-by-value. Tail calls are OCaml tail calls: the
`[@tailcall]` annotation is on `eval`, `choose`, and `apply`, and a
10,000,000-step loop is a test. `&&` and `||` skip the right operand when the
left one decides the result.

`Eval.program` starts from an empty world, so tests that do not want the
prelude stay pure. `Eval.initial` holds the built-ins. `Session` evaluates
the prelude into that world and then evaluates only the new declarations, so
a later REPL phrase does not print the earlier ones again.

## The language server

`Minml_lsp.Server` keeps the text of each open document. On `didOpen` and
`didChange` (full-document sync) it re-runs the whole front end on the new
text with the prelude prepended, and publishes diagnostics for that file only:
lexical, syntax, type, and pattern errors at severity 1, warnings at
severity 2. Syntax errors come from `program_recovering`, so several can
appear at once. `Infer.program_hover` is called only when a hover request
arrives; it returns the spans of expressions and their types, and the server
picks the smallest span that contains the cursor, among the spans from the
user's file only (the prelude is checked in the same run and has its own
spans). `Pos` converts positions and documents its UTF-16 limitation. `Rpc` frames messages and skips
any junk before a header. stdout carries only protocol frames: log lines and
failures go to stderr. An exception inside a handler is caught and logged to
stderr, and the server keeps reading, so a bad request cannot kill the
session. An unknown request method gets a JSON-RPC "method not found"
response.

## The command line

`parse_args` accepts `run`, `check`, `repl`, and `lsp`. The flags
(`--strict`, `--dump-ast`, `--dump-types`, `--dump-core`, `--dump-bytecode`,
`--opt`, `--backend`, `--color`) may sit anywhere among the words that follow
the program name. The REPL reads until `;;` outside a comment. `:type`,
`:env`, `:load`, and `:quit` run as soon as the line is complete. A definition
is kept only when type-checking, the strictness check, and evaluation all
succeed. Each phrase rechecks the prelude and the history; warnings are
filtered to the new filename. When stdin is a terminal, `bin/main.ml` uses the
`linenoise` package for line editing and stores history in `~/.minml_history`;
when stdin is not a terminal, it uses plain `input_line` with no editing
library.

## What is deliberately absent

There is no module system, no type-annotation syntax, no string type, no
guards or or-patterns, no decision trees, and no native-code compiler. Record
patterns and mutable record fields are not implemented. The pattern checker
returns one missing pattern. See Part 3 of `language.md`.
