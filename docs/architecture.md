# Architecture

```text
source
  -> Lexer.lex          ocamllex, nested comments, code-point columns
  -> Parse.program      Menhir table parser
  -> Infer.program      Hindley-Milner, then Exhaustive.warnings
  -> Eval.program       call-by-value interpreter
  -> Pretty             values, types, and the dumped AST
```

`bin/main.ml` only parses the command line and prints the two streams.
`Session` loads the prelude, type-checks, and evaluates. The library exposes
`Parse.program`, `Infer.program`, and `Eval.program` so each stage is tested
on its own.

## Modules

| Module | Role |
| --- | --- |
| `Syntax` | AST. Every node is a `located` value. |
| `Error` | Structured errors and warnings, the caret renderer, and `protect`. |
| `Lexer` | Tokens. A lex error is already an `Error.t`; the parser does not rewrap it. |
| `Parser` / `Parse` | The grammar. `Parse` feeds tokens to Menhir and attaches spans. |
| `Pretty` | Parentheses around every compound node, so a print shows the parse. |
| `Types` | Union-find type cells, levels, and the canonical printer. |
| `Unify` | Destructive unification with the occurs check. |
| `Infer` | Inference, generalization, data types, and pattern types. |
| `Exhaustive` | Maranget usefulness. One witness, no decision tree. |
| `Eval` | The interpreter, including `print_int` and `print_bool`. |
| `Prelude` | The text of `prelude.mml`, generated into `prelude.ml` by a Dune rule. |
| `Session` | `run`, `check`, the REPL, and the flags. |

## Locations and errors

Lines and columns are 1-based. The lexer counts code points, and later stages
copy those spans onto AST nodes. An error is a record of kind, location, and
payload. The renderer turns that record into text. Nothing in the pipeline
raises `Not_found`, `Failure`, or `Match_failure` out to the user: the entry
points (`Lexer.lex`, `Parse.program`, `Parse.expr`, `Infer.expr`,
`Infer.program`, `Infer.environment`, `Eval.expr`, `Eval.exec`) run under
`Error.protect`. A stack overflow becomes "Nesting too deep". Any other
exception becomes an internal error that includes `Printexc.to_string`.
`Out_of_memory` is reraised.

## Types

Unification writes into the `link` field of a type variable. The occurs check
walks the type before binding. Generalization uses levels: a variable is
generic when its level is deeper than the `let` being generalized. Each use
instantiates a scheme with fresh variables. An oracle mode, used only by
tests, generalizes by scanning the environment, and a property test checks
that the two modes agree.

`let rec` inserts a monomorphic binding, checks the body, then generalizes.
A constructor is instantiated from its declaration at each use. Every arm of
a `match` shares the scrutinee type and the result type. After inference,
`Exhaustive.warnings` builds a pattern matrix from the constructors in
declaration order.

The type printer walks the left side of an arrow before the right side, so
the first variable it meets is `'a`.

## Evaluation

The interpreter is call-by-value. Tail calls are OCaml tail calls: the
`[@tailcall]` annotation is on `eval`, `choose`, and `apply`, and a
10,000,000-step loop is a test. `&&` and `||` skip the right operand when the
left one decides the result.

`Eval.program` starts from an empty world, so tests that do not want the
prelude stay pure. `Eval.initial` holds the two printers. `Session` evaluates
the prelude into that world and then evaluates only the new declarations, so
a later REPL phrase does not print the earlier ones again.

## The command line

`parse_args` accepts `run`, `check`, and `repl`. The three flags may sit
anywhere among the words that follow the program name. The REPL reads until
`;;` outside a comment. `:type`, `:env`, `:load`, and `:quit` run as soon as
the line is complete. A definition is kept only when type-checking, the
strictness check, and evaluation all succeed. Each phrase rechecks the
prelude and the history; warnings are filtered to the new filename.

## What is deliberately absent

There is no module system, no type-annotation syntax, and no compiler. The
pattern checker returns one missing pattern. It does not build a decision
tree.
