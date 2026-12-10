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
| M-PARSE-5 | A syntax error uses a per-state message and does not swallow a lex error | `test/parse.ml` "let = 1", "a lex error is not turned into a syntax error"; `test/parse_messages.ml`; `test/cover.ml` "unexpected tokens" |
| M-PARSE-7 | Recovering parse reports several syntax errors and keeps a partial AST | `test/recovery.ml` |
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
| M-UI-3 | Interactive REPL uses linenoise + `~/.minml_history`; non-TTY stdin stays on plain `input_line` | `bin/main.ml`; README |
| M-NFR-1 | Random and mutated source never raises an uncaught exception | `test/property.ml` "random source never raises", "mutated source never raises" (10,000 cases each) |
| M-NFR-2 | Nesting of depth 10,000 does not crash | `test/property.ml` "ten thousand nested expressions stay caught" |
| M-NFR-3 | `fib 30` finishes in under 5 seconds | `test/bench.ml` "fib 30 finishes within five seconds" |
| M-NFR-4 | 1,000 lines type-check in under 100 ms | `test/bench.ml` "one thousand lines type-check within 100 milliseconds" |
| M-NFR-5 | Integration programs: lists, sorting, an expression evaluator, N-queens | `test/programs.ml` |
| M-NFR-6 | Statement coverage at least 85% | Measured, not a test. See below. |

## Stretch features

"S" rows are the stretch requirements. The stretch numbers follow the
project plan. Stretches 1 to 4 (strings, guards, or/as-patterns,
annotations) are in git stashes and not in the tag, and stretch 12
(decision trees) is not implemented, so none of them has a row.

| Id | Requirement | Test |
| --- | --- | --- |
| S5-1 | Record types, construction, access, update, parametric records | `test/records.ml` "record syntax forms", "polymorphic record and getx", "nested access, update, function field" |
| S5-2 | Record errors: missing, unknown, duplicate, and foreign fields; a type mismatch in a field | `test/records.ml` "record type errors" |
| S5-3 | Records behave the same on every backend | `test/regression.ml` "records, references, and sequences agree on every backend"; `test/vm.ml` "records" |
| S6-1 | `ref`, `!`, `:=`, and `;` parse with the documented precedence | `test/refs.ml` "ref syntax forms" |
| S6-2 | The value restriction: a weak variable prints `'_a`, and a polymorphic ref cannot be misused | `test/refs.ml` "value restriction soundness", "weak variables and still-polymorphic fun" |
| S6-3 | Closures over a ref; a non-unit sequence element warns; `ref` cannot be redefined | `test/refs.ml` "counter closure over a ref", "non-unit sequence warns", "ref cannot be redefined" |
| S6-4 | Refs evaluate the same on the VM | `test/vm.ml` "refs and sequences", "ref value prints like the interpreter" |
| S7-1 | Mutually recursive types and functions over them | `test/mutual_types.ml` "tree and forest syntax", "tree forest types and eval", "even and odd" |
| S7-2 | A missing case is found across a mutual group; group errors; records in a group | `test/mutual_types.ml` "missing case across mutual types", "mutual type errors", "records in a mutual group" |
| S8-1 | A specific message for the parser states that common mistakes reach | `test/parse_messages.ml` (15 tests, one per message shape) |
| S8-2 | The message file is complete and current for the grammar | Dune rule that runs `menhir --compare-errors` under `dune test` |
| S9-1 | Several syntax errors in one run, with a partial AST | `test/recovery.ml` "three syntax errors in three declarations", "error on the last line", "error in the first declaration then valid ones" |
| S9-2 | Illegal characters are skipped; the CLI skips type-checking after a syntax error | `test/recovery.ml` "illegal character is reported and skipped", "CLI reports all three and skips type checking" |
| S9-3 | Recovery terminates and caps its error list on garbage | `test/recovery.ml` "garbage input terminates with a capped error list"; `test/fuzz.ml` "recovery", "recovery mutated" |
| S9-4 | A file that parses as a whole is never split | `test/recovery.ml` "a column-1 let chain that parses is not split" |
| S10-1 | Error and warning colors; `--color=always` and `never` | `test/color.ml` (4 tests) |
| S13-1 | Core: every construct lowers, prints with `--dump-core`, and lifts back | `test/regression.ml` "--dump-core prints every Core construct"; `test/optimize.ml` "dump-core with --opt shows folded program" |
| S14-1 | The VM computes what the interpreter computes | `test/differential.ml` "suite programs match on both backends", "test/programs match on both backends", "generated well-typed terms agree (10000)"; `test/vm.ml` "programs vs interpreter" |
| S14-2 | Tail calls run in constant stack on the VM | `test/vm.ml` "ten million tail calls" |
| S14-3 | The VM has a frame-depth limit and a located "Stack overflow" | `test/vm.ml` "stack overflow is a clean runtime error"; `test/regression.ml` "the VM reports malformed bytecode as errors, never exceptions" |
| S14-4 | Division by zero and match failure keep their location on the VM | `test/vm.ml` "division by zero keeps the location", "match failure keeps the location" |
| S14-5 | `SWITCH_*` instructions give the same answers as the chain of tests | `test/vm.ml` "int switch", "bool switch", "constructors and match"; `test/regression.ml` "patterns agree on every backend" |
| S14-6 | `--dump-bytecode` prints every instruction the compiler emits | `test/vm.ml` "dump-bytecode is non-empty"; `test/regression.ml` "--dump-bytecode prints every instruction the compiler emits" |
| S14-7 | A malformed chunk is an error value, never an exception | `test/regression.ml` "the VM reports malformed bytecode as errors, never exceptions" |
| S14-8 | The reserved string and char instructions behave | `test/regression.ml` "the VM implements the reserved string and char instructions"; `test/vm.ml` "string_get out of bounds", "string and char values print with escapes" |
| S15-1 | Constant folding, dead-`let` removal, and inlining | `test/optimize.ml` "constant folding arithmetic and if", "dead code eliminates pure unused lets", "inline small non-recursive function", "node counts before and after optimize" |
| S15-2 | The optimizer does not fold a division by zero, drop an effect, or inline a `let rec` | `test/optimize.ml` "constant folding must NOT fold division by zero", "dead code must NOT drop impure RHS", "inline must NOT fire on let rec", "division by zero keeps location with --opt" |
| S15-3 | `--opt` never changes output or error location, on either backend | `test/opt_diff.ml` (4 tests, one with 10,000 generated terms) |
| S16-1 | `initialize`, `didOpen`, `didChange`, `didClose`, `hover`, `shutdown` | `test/lsp.ml` "initialize advertises full sync and hover", "didOpen type error then didChange clears it", "hover on id shows 'a -> 'a", "didClose clears the diagnostics and forgets the document" |
| S16-2 | Diagnostic ranges are 0-based; warning severity 2, error severity 1 | `test/lsp.ml` "analyze range for type error is 0-based", "a warning is severity 2 and a syntax error is severity 1" |
| S16-3 | Hover picks the smallest span, answers nothing outside the file, and never answers from the prelude | `test/lsp.ml` "hover picks the smallest span, and nothing outside any span", "hover never answers with a prelude span" |
| S16-4 | The reader and server survive garbage; stdout carries only frames | `test/lsp.ml` "garbage input does not crash the reader", "minml lsp writes only framed JSON to stdout"; `test/fuzz.ml` "lsp sessions", "lsp framing" |
| S17-1 | The extension's static files match the language: id, extension, activation, `minml.serverPath`, comments, brackets, keywords | `test/vscode.ml` (3 tests) |
| S18-1 | Four configurations agree on arithmetic, equality, patterns, records, refs, functions, strict mode | `test/regression.ml` (14 tests) |
| S18-2 | New syntax and new stages never raise an uncaught exception | `test/fuzz.ml` (7 properties plus the seed programs on every configuration) |
| S18-3 | The command line parses every flag and rejects the rest | `test/regression.ml` "argument parsing" |
| S18-4 | Witnesses for every kind of missing pattern | `test/regression.ml` "witnesses for every kind of missing pattern" |

## Mandatory requirements and stretch features with no test

- **M-NFR-6 (coverage of at least 85%).** `bisect-ppx-report summary` on this
  tree reports 5156/5885 points (**87.61%**). Nothing in `dune test` or in CI
  fails if that number drops. bisect_ppx 2.8.3 cannot be installed on OCaml 5.4
  without downgrading the compiler, and upstream master does not typecheck
  until `Pexp_function` is updated. The Dune instrumentation stanza is in
  `src/dune` and `lsp/dune`.
- **S11 (REPL line editing and history).** The interactive path needs a
  terminal. The piped path (plain `input_line`) is tested in
  `test/polish.ml`; `linenoise`, arrow keys, and `~/.minml_history` are not.
- **S17 at run time.** `editors/vscode/src/extension.js` is never executed by a
  test. Starting the server, the `minml.serverPath` setting, squiggles, and
  hover in VS Code were checked by hand only. `test/vscode.ml` checks the
  static files.
- **S16 with non-ASCII text.** `Pos` is documented as correct for ASCII and for
  characters below U+10000, and wrong after a character that needs a
  surrogate pair. No test places a multi-byte character before a diagnostic.
- **S16 hover on a document with a type error.** The server returns no hover
  there by design; no test pins that behavior.
- **S14 speed.** Nothing in `dune test` fails if the VM or the optimizer
  becomes slower. `test/bench_backends.ml` prints timings; `bin/bench.exe`
  produces `docs/benchmarks.md`. The only enforced limits are `fib 30` under
  5 s and 1,000 lines under 100 ms, on the interpreter.
- **S10 and `NO_COLOR`.** `--color=always` and `never` are tested; the
  `NO_COLOR` environment variable and terminal detection are not.
- **Unbounded recursion on the interpreter.** There is no test that a runaway
  non-tail recursion ends with a clean error, because it takes tens of
  seconds and about 2 GB; see `docs/bugs.md`.
- **A real error inside a column-1 `let ... in` chain.** The test records the
  spurious first error; there is no test for the desired behavior because the
  desired behavior is not implemented.
- **Function equality.** `test/regression.ml` records the current (wrong)
  message; no test expects a type error, which is the intended fix.
- **`Out_of_memory` is reraised by `Error.protect`.** Forcing that condition
  from a test is not reliable, so the clause has no snapshot.
- **The `Division_by_zero` handler around a non-zero divisor.** On this
  machine `min_int / -1` returns `min_int` and `min_int mod -1` returns `0`,
  so those `with` clauses do not run. `test/cover.ml` records the result.
  Division by zero itself is tested.
