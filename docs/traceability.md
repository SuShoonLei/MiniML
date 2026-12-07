# Requirements traceability

`docs/SRS` is not in this repository. The only file of that name nearby is
unrelated. The rows below are the mandatory requirements from the project
specification and from the phase prompts (diagnostics, the prelude, the
command line, and the reliability limits). "M" marks a requirement the
implementation must meet.

| Id | Requirement | Test |
| --- | --- | --- |
| M-LEX-1 | Nested comments, and `\n` or `\r\n` lines | `test/lex.ml` "nested comments and positions across lines", "line breaks are LF or CRLF" |
| M-LEX-2 | An illegal character or an unclosed comment is a located lex error | `test/lex.ml` "illegal character", "unterminated comment" |
| M-LEX-3 | An integer that does not fit in 63 bits is an error | `test/lex.ml` "integer overflow is an error"; `test/cover.ml` "unexpected tokens" |
| M-PARSE-1 | Precedence and associativity of the operators and of application | `test/parse.ml` "multiplication binds tighter than addition", "addition and subtraction associate to the left", "application associates to the left" |
| M-PARSE-2 | A bar binds to the nearest `match` | `test/parse.ml` "a bar belongs to the nearest match" |
| M-PARSE-3 | Unary minus, and several parameters on one `fun` or `let` | `test/parse.ml` "unary minus", "several parameters stay on one fun or let" |
| M-PARSE-4 | Every AST node keeps a source span | `test/parse.ml` "spans cover every node of 1+2" |
| M-PARSE-5 | A syntax error names the unexpected token and does not swallow a lex error | `test/parse.ml` "let = 1", "a lex error is not turned into a syntax error"; `test/cover.ml` "unexpected tokens" |
| M-PARSE-6 | Printing a term and parsing it again yields the same tree | `test/property.ml` "parse and print round trip" (10,000 cases) |
| M-TY-1 | `fun x -> x` has type `'a -> 'a` | `test/infer.ml` "identity" |
| M-TY-2 | `let` generalizes; a `fun` parameter does not | `test/infer.ml` "let generalizes id", "a lambda-bound variable is not generalized" |
| M-TY-3 | The occurs check rejects `fun x -> x x` | `test/infer.ml` "occurs check" |
| M-TY-4 | `if` expects `bool` | `test/infer.ml` "if condition must be bool" |
| M-TY-5 | `map` has type `('a -> 'b) -> 'a list -> 'b list` | `test/infer.ml` "map"; `test/data.ml` "map" |
| M-TY-6 | `let rec` is monomorphic in its body, then generalized | `test/infer.ml` "let rec and", "polymorphic map" |
| M-TY-7 | Unification is symmetric, and success means the two sides are equal | `test/infer.ml` "unify succeeds only when the two sides match", "unify is symmetric" (10,000 cases) |
| M-TY-8 | Levels and the environment scan generalize the same variables | `test/infer.ml` "oracle and levels agree" |
| M-TY-9 | Tuples, parametric recursive types, and constructor instantiation | `test/data.ml` "tuples", "a parametric recursive tree", "constructors are instantiated at each use", "two type parameters" |
| M-TY-10 | Match arms share the scrutinee type and the result type | `test/data.ml` "match arms share a result type" |
| M-TY-11 | Reject an unbound name, an unbound constructor, an unbound type, the wrong arity, a repeated constructor, and a repeated pattern variable | `test/data.ml` "rejected declarations and names", "a pattern variable bound twice"; `test/infer.ml` "unbound value suggests a close name" |
| M-TY-12 | A well-typed term's value inhabits its type | `test/property.ml` "evaluation preserves types" (10,000 cases) |
| M-PAT-1 | A missing constructor is reported with a concrete witness | `test/exhaustive.ml` "list match missing Nil", "tree match missing Leaf", "tree match missing a nested Node", "int literals", "bool literals" |
| M-PAT-2 | An arm that can never match is redundant | `test/exhaustive.ml` "arm after a wildcard is redundant" |
| M-PAT-3 | Usefulness agrees with an enumeration of the values | `test/exhaustive.ml` "usefulness agrees with enumeration" (10,000 cases) |
| M-PAT-4 | A non-exhaustive match is a warning; `--strict` makes it an error and skips evaluation. A redundant arm stays a warning | `test/polish.ml` "a missing pattern is a warning until --strict", "a redundant arm stays a warning" |
| M-PAT-5 | A match that fails at run time is `Match_failure` | `test/eval.ml` "match failure" |
| M-EV-1 | Call-by-value closures, and `let rec` | `test/eval.ml` "closures", "factorial", "fib" |
| M-EV-2 | A tail-recursive loop of 10,000,000 steps completes | `test/eval.ml` "a tail-recursive loop of ten million steps" |
| M-EV-3 | Division by zero is a located runtime error. `&&` skips a discarded operand | `test/eval.ml` "division by zero", "&& does not evaluate a discarded operand" |
| M-EV-4 | A well-typed program does not produce an internal error | `test/property.ml` "well typed programs do not hit an internal error" (10,000 cases) |
| M-EV-5 | Applying a non-function or a constructor of the wrong arity is an internal error when evaluation is reached anyway | `test/eval.ml` "applying a non-function", "constructor arity"; `test/cover.ml` "runtime and ill-typed evaluation" |
| M-DIA-1 | The message shows the file, the line, the columns, the source line, and a caret | `test/render.ml` "type mismatch", "caret covers the whole span" |
| M-DIA-2 | A type mismatch states the actual type and the expected type, with canonical names | `test/polish.ml` "type mismatch names both types"; `test/render.ml` "type mismatch" |
| M-DIA-3 | A close unbound name gets "Did you mean ...?" | `test/polish.ml` "close names get a suggestion"; `test/infer.ml` "unbound value suggests a close name" |
| M-DIA-4 | Errors and warnings go to stderr, results to stdout, and the status is non-zero after an error | `test/polish.ml` "a missing pattern is a warning until --strict"; `test/programs.ml`; `test/cover.ml` "session flags, missing files, and repl mistakes" |
| M-PRE-1 | The prelude type-checks with no warnings and provides `map`, `filter`, the folds, `length`, `append`, `rev`, `fst`, `snd`, and `not` | `test/polish.ml` "prelude type-checks with no warnings", "builtins and prelude functions" |
| M-PRE-2 | `print_int` and `print_bool` are `int -> unit` and `bool -> unit` | `test/polish.ml` "builtins and prelude functions" |
| M-UI-1 | `run`, `check`, and `repl`, with `--strict`, `--dump-ast`, and `--dump-types` | `test/polish.ml` "dump the ast and the types"; `test/cover.ml` "session flags, missing files, and repl mistakes" |
| M-UI-2 | The REPL keeps history, reads until `;;`, and answers `:type`, `:env`, `:load`, and `:quit` | `test/polish.ml` "the repl keeps definitions", "repl commands and multi-line input"; `test/cover.ml` "session flags, missing files, and repl mistakes" |
| M-NFR-1 | Random and mutated source never raises an uncaught exception | `test/property.ml` "random source never raises", "mutated source never raises" (10,000 cases each) |
| M-NFR-2 | Nesting of depth 10,000 does not crash | `test/property.ml` "ten thousand nested expressions stay caught" |
| M-NFR-3 | `fib 30` finishes in under 5 seconds | `test/bench.ml` "fib 30 finishes within five seconds" |
| M-NFR-4 | 1,000 lines type-check in under 100 ms | `test/bench.ml` "one thousand lines type-check within 100 milliseconds" |
| M-NFR-5 | Integration programs: lists, sorting, an expression evaluator, N-queens | `test/programs.ml` |
| M-NFR-6 | Statement coverage at least 85% | Measured, not a test. See below. |

## Mandatory requirements with no test

- **M-NFR-6.** `bisect-ppx-report summary` on this tree reports 2190/2512
  (87.18%). Nothing in `dune test` or in CI fails if that number drops.
  bisect_ppx 2.8.3 cannot be installed on OCaml 5.4 without downgrading the
  compiler, and upstream master does not typecheck until `Pexp_function` is
  updated. The Dune instrumentation stanza is in `src/dune`.
- **`Out_of_memory` is reraised by `Error.protect`.** Forcing that condition
  from a test is not reliable, so the clause has no snapshot.
- **The `Division_by_zero` handler around a non-zero divisor.** On this
  machine `min_int / -1` returns `min_int` and `min_int mod -1` returns `0`,
  so those `with` clauses do not run. `test/cover.ml` records the result.
  Division by zero itself is tested.
