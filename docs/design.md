# Design decisions, and what I would change

## Decisions

**Menhir's table interpreter.** The parser is compiled with `--table`, so a
deeply parenthesized term uses a heap stack. Ten thousand parentheses around
`1`, and the same depth of nested `let` and `fun`, parse and type-check. If a later change overflows the OCaml stack, `Error.protect`
turns that into a located "Nesting too deep" error instead of a crash. The
specification allows either success or a clean error.

**Levels, checked against an oracle.** Generalization uses levels because
scanning the whole environment at every `let` is the slower and easier to
get wrong of the two. The tests still run both. `test/infer.ml` generates
terms and requires the oracle and the level algorithm to infer the same
type. That is the check I trust for the implementation, not a comment that
says the two are equivalent.

**One usefulness procedure, one witness.** Exhaustiveness is Maranget's
usefulness test on a matrix. It does not compile the match to a decision
tree. A warning needs one concrete missing pattern, and the tests lock the
witnesses (`Nil`, `Leaf`, `Node (Node (_, _, _), _, Leaf)`, and so on). A
decision tree would be faster on large matches and harder to explain. These
matches are small.

**The prelude is text, not a special case inside inference.** `prelude.mml`
is copied into `prelude.ml` by a Dune rule. `Session` parses it and prepends
the declarations. `Infer.program` and `Eval.program` do not load it
themselves. A test can declare its own `'a list` without colliding with
`Nil` and `Cons`. The cost is that the REPL rechecks the prelude on every
phrase.

**An interpreter, with tail calls.** The language does not need a compiler
for the programs it runs. `fib 30` is an ordinary recursive function and
finishes well under five seconds. Tail position is real: the body of a
function, the branches of `if`, the chosen arm, and the body of `let` are
tail calls, and a ten-million-step loop is a test.

**`--strict` promotes only non-exhaustive matches.** A redundant arm is
still a warning, and the program still runs. That matches the request that
strictness is about missing patterns. Both diagnostics use the same payload;
only the session decides which one fails the process.

**63-bit integers, and the type printer walks left to right.** Integers are
OCaml `int`, documented as 63 bits, because a bigint library would be a
second language. The type printer used to build the string with `^`. OCaml
evaluates the right operand of `^` first, so the first variable to be named
was the one on the right of the arrow. The printer now names the left side,
then the right side, with `let`.

**Constructors of several types are one tuple.** `Node of 'a tree * 'a * 'a tree`
is a constructor of one argument, and that argument is a triple. The pattern
is `Node (l, x, r)`. Treating each `*` as a separate argument would disagree
with the grammar and with every later phase.

## What I would change

**Stop rechecking the prelude.** The REPL type-checks `prelude @ history @
phrase` from scratch. That is simple and it keeps one code path, and it is
already slower than it needs to be. I would keep the inferred schemes and
the constructor environment from the previous phrase and only check the new
declarations.

**Make deep terms succeed, not merely fail cleanly.** `Error.protect` is a
backstop. Ten thousand nested `fun`s happen to fit today. A type checker
with an explicit heap stack would make the depth limit a choice instead of
a property of the OCaml runtime.

**Separate printing from the value.** `print_int 42` writes `42` and returns
`()`. The REPL then prints `()`, so the user sees `42()`. I would either not
print `unit`, or make the built-ins the only output of that phrase.

**Give the pattern checker a decision tree once matches get large.** The
matrix is the right algorithm to test. It allocates a lot of rows for a
match on several boolean columns. A tree would be the production version;
the matrix would stay as the oracle, the way levels and the generalization
scan sit side by side now.

**Vendor a coverage tool that builds on OCaml 5.4.** The Dune stanza is in
place, and a patched bisect_ppx reports 87%. The patch should not live only
on one machine. I would wait for an upstream release that understands
`Pexp_function`'s three arguments, then turn the 85% figure into a CI check.
