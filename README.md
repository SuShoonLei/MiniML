# MiniML

MiniML is a small statically typed language in the ML family, implemented in
OCaml. It infers Hindley-Milner types, checks pattern matches, and runs
programs in an interpreter. It is a teaching language: there is no native-code
compiler, no OCaml interop, and no module system.

From a fresh checkout to a running program takes a few commands. The steps
below assume `opam` is already installed.

## Install and run

```sh
opam install dune menhir ppx_expect qcheck --yes
eval $(opam env)
dune build
dune exec bin/main.exe -- repl
```

At the `minml>` prompt, finish a phrase with `;;`:

```text
minml> let id = fun x -> x;;
minml> id 1;;
1
minml> :quit
```

Run a file, or only type-check it:

```sh
dune exec bin/main.exe -- run test/programs/eval.mml
dune exec bin/main.exe -- check test/programs/eval.mml
```

Flags may appear anywhere after the command name: `--strict`, `--dump-ast`,
`--dump-types`. `--strict` turns a non-exhaustive match into an error and skips
evaluation. A redundant arm stays a warning. `--dump-ast` prints the phrase
before its value. `--dump-types` prints the type of each top-level expression.

Results go to stdout. Errors and warnings go to stderr. The process exits with
a non-zero status when any error occurred. A bad command line exits with
status 2.

Run the tests:

```sh
dune test
```

`dune build` and `dune test` both exit 0 and print nothing when the tree is
healthy.

The language is described in [docs/language.md](docs/language.md). The
implementation is described in [docs/architecture.md](docs/architecture.md).

## Coverage

`src/dune` asks Dune to instrument the library with `bisect_ppx` when you pass
`--instrument-with bisect_ppx`. That package's 2.8.3 release does not install
on OCaml 5.4: the solver wants to downgrade the compiler. Current upstream
master also fails to typecheck, because `Pexp_function` now carries a
parameter list, a constraint, and a body.

With a local patch of that match, `dune test --instrument-with bisect_ppx`
visits **2190 of 2512 points (87.18%)**, above the 85% target.
`bisect-ppx-report summary --per-file` prints the per-file numbers. The
percentage is not checked in CI, because CI stays on the unmodified OCaml 5.4
packages.

## Layout

```text
bin/main.ml          command line and REPL
src/                 the minml library
src/prelude.mml      lists, options, and the standard functions
test/                ppx_expect snapshots, properties, and benchmarks
test/programs/       list library, insertion sort, an evaluator, N-queens
docs/                language, architecture, design notes, bugs, traceability
```

Integers are OCaml's native integers: 63 bits on a 64-bit platform.
