# MiniML

MiniML is a small statically typed language in the ML family, implemented in
OCaml. It infers Hindley-Milner types, checks pattern matches, and runs
programs on an AST interpreter or on a bytecode VM. It also has records,
references, mutually recursive types, recovering syntax errors with specific
messages, an optimizer, a language server, and a VS Code extension. It is a
teaching language: there is no native-code compiler, no OCaml interop, and no
module system.

The release tag is `stretch-v1.0`. Strings, guards, or/as-patterns, type
annotations, and decision trees are **not** in it; see
[docs/language.md](docs/language.md), Part 3.

## Install and run

```sh
opam install dune menhir ppx_expect qcheck linenoise yojson --yes
eval $(opam env)
dune build
dune exec bin/main.exe -- repl
```

At the `minml>` prompt, finish a phrase with `;;`. When stdin is a terminal,
the REPL uses linenoise: arrow keys edit the line, up/down walk history, and
history is stored in `~/.minml_history`. Piped input skips linenoise.
`:type e`, `:env`, `:load file`, and `:quit` are REPL commands.

```text
minml> let id = fun x -> x;;
minml> id 1;;
1
minml> :quit
```

## Commands

```text
minml run   [flags] file.mml     type-check, then run
minml check [flags] file.mml     type-check only
minml repl  [flags]              interactive
minml lsp                        language server on stdin/stdout
```

From a checkout, write `dune exec bin/main.exe -- run test/programs/eval.mml`,
or use the built binary `_build/default/bin/main.exe`.

| Flag | Applies to | Meaning |
| --- | --- | --- |
| `--strict` | run, check, repl | A non-exhaustive match is an error and the program is not run. A redundant arm stays a warning. |
| `--dump-ast` | run, check, repl | Print each phrase, fully parenthesized, before its value. |
| `--dump-types` | run, check, repl | Print the type of each top-level expression. |
| `--dump-core` | run | Print the Core program (after `--opt` if given). Includes the prelude. |
| `--dump-bytecode` | run | Print the VM instructions. Includes the prelude. |
| `--opt` | run | Lower to Core, fold constants, drop dead `let`s, inline small calls, then run. Output and error locations do not change. |
| `--backend=interpreter\|vm` | run | The default is the interpreter. `--backend vm` also works. |
| `--color=auto\|always\|never` | all | Color for diagnostics on stderr. `auto` colors a terminal and honors `NO_COLOR`. |

Flags may appear anywhere after the command name. Results go to stdout. Errors
and warnings go to stderr. The process exits with status 1 when any error
occurred, and 2 for a bad command line.

```sh
dune exec bin/main.exe -- run --backend=vm --opt test/programs/queens.mml
dune exec bin/main.exe -- run --dump-types test/programs/eval.mml
dune exec bin/main.exe -- run --strict --color=never test/programs/lists.mml
```

## Editor support

`minml lsp` reports errors and warnings as you type and shows the type of the
expression under the cursor on hover. The VS Code extension in
`editors/vscode` starts it. It is for local use and is not published.

```sh
dune build                       # builds _build/default/bin/main.exe
cd editors/vscode
npm install
code .                           # then press F5 (Extension Development Host)
```

In the new window, open a `.mml` file. A type error is underlined, and
hovering an expression shows its type. If `minml` is not on your `PATH`, set
`minml.serverPath` in Settings to the absolute path of
`_build/default/bin/main.exe`. To make an installable file, run
`npx vsce package` in `editors/vscode` and install the `.vsix` with
`code --install-extension`.

## Tests, fuzzing, benchmarks, coverage

```sh
dune build && dune test          # silent when healthy
```

`dune test` runs about 230 snapshot tests and the property tests (10,000 cases
each). `MINML_FUZZ_COUNT=100000 MINML_FUZZ_SEED=7 dune test --force` runs the
fuzzers at a larger scale with a different seed. Four configurations
(interpreter, interpreter `--opt`, VM, VM `--opt`) must agree on every program
in `test/regression.ml` and `test/differential.ml`.

```sh
dune exec bin/bench.exe -- docs/benchmarks.md    # about one minute, run it alone
```

writes the timing tables in [docs/benchmarks.md](docs/benchmarks.md).

`src/dune` and `lsp/dune` ask Dune to instrument the libraries with
`bisect_ppx` when you pass `--instrument-with bisect_ppx`. That package's
2.8.3 release does not install on OCaml 5.4: the solver wants to downgrade the
compiler. Current upstream master also fails to typecheck, because
`Pexp_function` now carries a parameter list, a constraint, and a body. With a
local patch of that match, set an absolute `BISECT_FILE` and run

```sh
BISECT_FILE=/tmp/cov/run dune test --force --instrument-with bisect_ppx
bisect-ppx-report summary --coverage-path /tmp/cov
```

The last measurement was **5156 of 5885 points (87.61%)**, above the 85%
target. The percentage is not checked in CI, which stays on the unmodified
packages.

## Documentation

- [docs/language.md](docs/language.md): syntax, typing rules, examples, and
  example errors for every feature, and what is not included.
- [docs/architecture.md](docs/architecture.md): the pipeline and the modules.
- [docs/design.md](docs/design.md): design decisions, the alternatives, and
  what I would change.
- [docs/bugs.md](docs/bugs.md): the bugs I hit.
- [docs/traceability.md](docs/traceability.md): requirement to test, and the
  features that have no test.
- [docs/benchmarks.md](docs/benchmarks.md): timings.

## Layout

```text
bin/main.ml          command line and REPL
bin/bench.ml         benchmark generator
src/                 the minml library (lexer to VM)
src/prelude.mml      lists, options, and the standard functions
lsp/                 the minml_lsp library (language server)
editors/vscode/      VS Code extension
test/                ppx_expect snapshots, properties, fuzzers
test/programs/       list library, insertion sort, an evaluator, N-queens
docs/                language, architecture, design, bugs, traceability, benchmarks
```

Integers are OCaml's native integers: 63 bits on a 64-bit platform.
