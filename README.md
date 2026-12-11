# MiniML

MiniML: a small statically typed functional language, implemented in OCaml.

[![CI](https://github.com/OWNER/REPO/actions/workflows/ci.yml/badge.svg)](https://github.com/OWNER/REPO/actions/workflows/ci.yml)

MiniML is a teaching language in the ML family. It infers all types, checks
pattern matches, and runs programs on a tree-walking interpreter or a bytecode
VM. It is not a production language: there is no native-code compiler, no OCaml
interop, and no module system.

## Highlights

- Hindley-Milner inference with let-polymorphism and the value restriction
  (weak variables print as `'_a`).
- Algebraic data types: parametric, recursive, and mutually recursive. Also
  records, references (`ref`, `!`, `:=`), and sequences.
- Pattern matching with exhaustiveness and redundancy checking. A
  non-exhaustive match reports a concrete missing pattern.
- Located errors with the source line, a caret underline, and "Did you mean
  ...?" suggestions. A run can report several syntax errors, each with a
  message specific to the parser state.
- A REPL, a bytecode VM, an optimizer (`--opt`), and a language server (`lsp`).
  A VS Code extension is included in `editors/vscode`.
- Tail calls run in constant stack on both backends.

## A short example

`examples/tree.mml` builds a binary search tree and lists it in order. `Nil`,
`Cons`, `append`, and `fold_left` come from the built-in prelude (lists,
options, and a few list functions), so the program does not define them.

```ocaml
type 'a tree = Leaf | Node of 'a tree * 'a * 'a tree;;

let rec insert x t =
  match t with
  | Leaf -> Node (Leaf, x, Leaf)
  | Node (l, v, r) ->
      if x < v then Node (insert x l, v, r) else Node (l, v, insert x r);;

let rec to_list t =
  match t with
  | Leaf -> Nil
  | Node (l, v, r) -> append (to_list l) (Cons (v, to_list r));;

to_list (fold_left (fun t x -> insert x t) Leaf (Cons (3, Cons (1, Cons (2, Nil)))))
```

```sh
dune exec bin/main.exe -- run examples/tree.mml
```

```text
Cons (1, Cons (2, Cons (3, Nil)))
```

A type error (`examples/type_error.mml`) shows its location and both types. The
exit status is 1.

```ocaml
let nums = Cons (1, Cons (2, Nil));;

map 5 nums
```

```text
Error: Type mismatch at examples/type_error.mml, line 3, characters 5-6
  3 | map 5 nums
          ^
  This expression has type int
  but an expression of type 'a -> 'b was expected
```

## Quick start

Platforms: Linux, macOS, and Windows through WSL (install opam and run every
command inside WSL). So far the author has run it only on macOS (Apple Silicon,
OCaml 5.4.1, dune 3.25). The CI workflow targets Ubuntu with OCaml 5.4. The
build needs dune 3.17 or newer. Other OCaml versions are untested.

You need [opam](https://opam.ocaml.org/). If you have never used it, run
`opam init` once first.

```sh
git clone https://github.com/OWNER/REPO.git   # use the real URL
cd REPO
opam switch create minml 5.4.1
eval $(opam env --switch=minml)
opam install dune menhir ppx_expect qcheck linenoise yojson --yes
dune build
dune test
dune exec bin/main.exe -- run examples/tree.mml
```

Expected times on an Apple M2 Pro: switch creation 2 minutes (it compiles
OCaml), dependencies 1.5 minutes, build 3 seconds, tests 25 seconds. The
`eval` line only affects the current terminal: run it again in a new one. The
first `dune build` prints "Read 107 sample input sentences ..." three times.
That is normal. A passing `dune test` prints nothing and exits with status 0.

There is no installed `minml` command. `bin/main.exe` is a dune target, not a
file in the repository: `dune exec bin/main.exe --` builds it if needed and
runs it. The built program is `_build/default/bin/main.exe`.

## Usage

Commands (flags may appear anywhere after the command name):

| Command | Meaning |
| --- | --- |
| `dune exec bin/main.exe -- run [flags] FILE` | Type-check, then run. |
| `dune exec bin/main.exe -- check [flags] FILE` | Type-check only. |
| `dune exec bin/main.exe -- repl [flags]` | Interactive session. |
| `dune exec bin/main.exe -- lsp` | Language server on stdin and stdout. |

| Flag | Commands | Meaning |
| --- | --- | --- |
| `--strict` | run, check, repl | A non-exhaustive match is an error; the program does not run. |
| `--dump-ast` | run, check, repl | Print each phrase, fully parenthesized, before its value. |
| `--dump-types` | run, check, repl | Print the type of each top-level expression. |
| `--color=auto\|always\|never` | run, check, repl | Color on stderr. `auto` colors a terminal and honors `NO_COLOR`. |
| `--backend=interpreter\|vm` | run | Choose the backend (default: interpreter). |
| `--opt` | run | Constant folding, dead `let` removal, and inlining before running. |
| `--dump-core` | run | Print the Core program (after `--opt`), prelude included. |
| `--dump-bytecode` | run | Print VM instructions. Only effective with `--backend=vm`. |

Results go to stdout; errors and warnings go to stderr. Exit status: 0 on
success, 1 if any error occurred, 2 for a bad command line. There is no
`--help`: a bad or missing argument prints the usage text and exits 2.

REPL commands: `;;` ends a phrase (phrases may span lines); `:type EXPR` prints
a type; `:env` prints the types in scope, prelude included; `:load FILE` loads a
`.mml` file; `:quit` leaves. A real session (input shown after each prompt):

```text
minml> let double x = x * 2;;
minml> double 21;;
42
minml> :type double
int -> int
minml> map double (Cons (1, Cons (2, Nil)));;
Cons (2, Cons (4, Nil))
minml> :quit
```

## The language in 2 minutes

Each snippet is a complete program; save it to a `.mml` file and run it. The
output is in the comment. Top-level phrases end with `;;`; the last phrase may
omit it. Without `;;`, a following line is read as more arguments. Lists have
no `[1; 2]` syntax: write `Cons (1, Cons (2, Nil))`. Full details:
[docs/language.md](docs/language.md).

```ocaml
(* Let and functions *)
let square x = x * x;;
let add = fun a b -> a + b;;
(square 5, add 2 3)                          (* (25, 5) *)
```

```ocaml
(* Polymorphism: no annotations needed *)
let twice f x = f (f x);;
(twice (fun n -> n + 1) 5, twice not true)   (* (7, true) *)
```

```ocaml
(* Data types. The prelude provides list (Nil, Cons) and option (None, Some). *)
type color = Red | Green | Blue;;
type shape = Circle of int | Rect of int * int;;
(Cons (Red, Cons (Blue, Nil)), Rect (3, 4))  (* (Cons (Red, Cons (Blue, Nil)), Rect (3, 4)) *)
```

```ocaml
(* Tuples. fst and snd are in the prelude. *)
let swap p = match p with (a, b) -> (b, a);;
(swap (1, true), fst (1, 2), snd (1, 2))     (* ((true, 1), 1, 2) *)
```

Pattern matching (saved as `nonex.mml`). A match that misses a case still runs, but warns and names a
missing pattern. With `--strict` the warning is an error.

```ocaml
type color = Red | Green | Blue;;
let code c = match c with Red -> 1 | Green -> 2;;
code Red
```

```text
1
Warning: Non-exhaustive match at nonex.mml, line 2, characters 14-48
  2 | let code c = match c with Red -> 1 | Green -> 2;;
                   ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  This pattern-match is not exhaustive.
  Missing pattern: Blue
```

Integers are OCaml native integers: 63 bits on a 64-bit platform. They wrap, so
`4611686018427387903 + 1` is `-4611686018427387904`. Not implemented: strings
and characters, guards (`when`), or-patterns, as-patterns, type annotations,
record patterns, and floats.

## How it works

```text
source -> lexer -> parser (with recovery) -> AST -> type checker -> pattern checker
       -> interpreter                               (default)
       -> [--opt: Core -> optimizer -> AST] -> bytecode compiler -> VM   (--backend=vm)
```

The language server reuses the front end. There is no decision-tree stage. More:
[docs/architecture.md](docs/architecture.md).

| Module | Purpose |
| --- | --- |
| `Syntax`, `Lexer`, `Parse` | AST and locations; tokens; parsing over the Menhir grammar, with recovery. |
| `Types`, `Unify`, `Infer` | Union-find types and printer; destructive unification with occurs check; inference. |
| `Exhaustive` | Usefulness checking for matches, with witnesses. |
| `Eval` | Call-by-value interpreter with tail calls. |
| `Pretty`, `Error` | Printing of ASTs and values; structured errors and the caret renderer. |
| `Core`, `Lower`, `Optimize` | Desugared IR; conversion to and from the AST; the `--opt` passes. |
| `Bytecode`, `Compile`, `Vm` | Instruction set, compiler, and stack VM. |
| `Prelude`, `Session` | Prelude source text; running, checking, and the REPL. |
| `Minml_lsp` (`lsp/`) | Position conversion, JSON-RPC framing, and the language server. |

## Testing

```sh
dune test            # add --force to rerun everything
```

- **Snapshot tests:** 232 `ppx_expect` tests in 28 files. They cover each stage
  on its own and the rendered error text.
- **Property-based:** 12 QCheck properties at 10,000 cases each: parse and print
  round trip, evaluation preserving types, no internal error on well-typed
  programs, unification, usefulness against an enumeration of values, and
  backend and `--opt` agreement on generated terms. A separate fixed-program
  test checks that levels and an environment scan infer the same types.
- **Integration and differential:** whole programs in `test/programs` (lists,
  sorting, an evaluator, N-queens) run on four configurations (interpreter and
  VM, each with and without `--opt`), which must agree.
- **Fuzzing:** 7 properties on random, mutated, and token-soup source and on
  language-server messages, 10,000 cases each. To scale up:
  `MINML_FUZZ_COUNT=100000 MINML_FUZZ_SEED=7 dune test --force`.
- **Coverage:** 87.61% (5156 of 5885 points) over `src/` and `lsp/`. It needs a
  locally patched `bisect_ppx`; the released one does not build on OCaml 5.4. CI
  does not measure it.

[docs/traceability.md](docs/traceability.md) maps requirements to tests and
lists what has none.

## Performance

From [docs/benchmarks.md](docs/benchmarks.md): 2026-12-10, Apple M2 Pro, 16 GB,
macOS arm64. Wall-clock seconds for parse, type-check, and run.

| Benchmark | interpreter | interpreter `--opt` | vm | vm `--opt` |
| --- | ---: | ---: | ---: | ---: |
| fib 30 | 0.278 | 0.271 | 0.403 | 0.401 |
| loop 10M | 1.191 | 1.168 | 1.273 | 1.269 |
| sort 100000 | 1.912 | 1.862 | 2.736 | 2.731 |
| queens 8 | 0.033 | 0.031 | 0.033 | 0.033 |

The VM is slower than the interpreter. `--opt` makes no measurable difference.

## Project status and roadmap

- [x] Lexer, Menhir parser, inference, pattern checker, interpreter, REPL
- [x] Records, references, value restriction, mutually recursive types
- [x] Per-state syntax messages, error recovery, colored diagnostics
- [x] Core IR, optimizer, bytecode compiler, VM
- [x] Language server and VS Code extension (the extension has no automated
      run-time test)
- [ ] Strings, guards, or/as-patterns, type annotations: built on separate
      branches, kept in git stashes, not merged
- [ ] Decision trees for pattern matching (not started)
- [ ] Reject function equality in the type checker (today it fails at run time
      with a misleading message)
- [ ] Clean stop for runaway recursion in the interpreter (the VM has one)
- [ ] An installable `minml` executable; hover while a file has a type error
Known problems: [docs/bugs.md](docs/bugs.md).

## Design decisions

- **Levels, checked against an oracle.** Generalization uses levels. A test
  compares them with a slower environment-scan version on a fixed list of
  programs.
- **Menhir with per-state messages.** The parser uses `--table`, each state has
  a hand-written message, and `dune test` fails if the message file is stale.
- **One usefulness test, one witness.** Maranget's algorithm reports one
  concrete missing pattern. There is no decision tree.
- **Real tail calls.** OCaml tail calls in the interpreter, a `TAIL_CALL`
  instruction in the VM. A ten-million-step loop is a test.
- **Core only for the optimizer.** `--opt` rewrites Core and converts back to the
  AST, so both backends are unchanged. It shows no speed-up.

Alternatives and tradeoffs: [docs/design.md](docs/design.md).

## Repository layout

```text
bin/            command line, REPL, benchmark program
src/            the minml library (lexer to VM) and prelude.mml
lsp/            the minml_lsp library (language server)
editors/vscode/ VS Code extension
examples/       programs used in this README
test/           snapshot, property, differential, and fuzz tests
test/programs/  integration programs
docs/           language, architecture, design, bugs, traceability, benchmarks
```

## References

- Benjamin C. Pierce, *Types and Programming Languages*.
- Luc Maranget, "Warnings for pattern matching".
- Oleg Kiselyov, "How OCaml type checker works".
- Robert Nystrom, *Crafting Interpreters*.
- Luis Damas and Robin Milner, "Principal type-schemes for functional programs".
