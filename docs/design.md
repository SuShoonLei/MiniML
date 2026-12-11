# Design decisions, and what I would change

## Decisions

**Menhir's table interpreter and `.messages`.** The parser is compiled with
`--table`, so a deeply parenthesized term uses a heap stack. Ten thousand
parentheses around `1`, and the same depth of nested `let` and `fun`, parse
and type-check. If a later change overflows the OCaml stack, `Error.protect`
turns that into a located "Nesting too deep" error instead of a crash. The
specification allows either success or a clean error. Syntax errors use
Menhir's `.messages` file: Dune compiles `src/parser.messages` to
`Parser_messages.message`, and `dune runtest` fails when that file is stale
relative to the grammar (`--compare-errors`). After editing `parser.mly`,
regenerate and merge messages with:

```text
menhir src/parser.mly --table --list-errors > /tmp/parser.messages.new
menhir src/parser.mly --table \
  --update-errors src/parser.messages > /tmp/parser.messages.updated
# review /tmp/parser.messages.updated (or merge with .new), then:
cp /tmp/parser.messages.updated src/parser.messages
dune build   # recompiles Parser_messages via --compile-errors
dune runtest # includes --compare-errors
```

**Syntax error recovery.** `Parse.program` still fails on the first error.
`Parse.program_recovering` (used by the CLI) first parses the whole file, and
only if that fails splits the token stream at
top-level boundaries—`let` or `type` at column 1, or after `;;`—parses each
chunk, and collects up to 20 errors with a partial AST of the chunks that
succeeded. Illegal characters are reported and skipped by the lexer. If any
syntax error remains, type-checking is skipped; recovered lex errors alone still
allow type-checking, but the process exits non-zero. Limitation: in a file
that has an error, a nested `let` or `type` that begins at column 1 is treated
as a boundary.

**Levels, checked against an oracle.** Generalization uses levels because
scanning the whole environment at every `let` is the slower and easier to
get wrong of the two. The tests still run both. `test/infer.ml` runs a fixed
list of hand-written programs (it does not generate terms) and requires the
oracle and the level algorithm to infer the same type. That is the check I trust for the implementation, not a comment that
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
for the programs it runs, and the interpreter remains the default backend (the
VM below is an alternative). `fib 30` is an ordinary recursive function and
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

## Decisions made in the stretch features

Each entry says what I chose, the alternative I did not take, and what the
choice costs. The stretch numbers are the ones in the project plan. Stretches
1 to 4 (strings, guards, or/as-patterns, annotations) and 12 (decision trees)
are **not** in this tree; see the last entry.

**Records: field names are global (stretch 5).** *Chose:* a field name
belongs to exactly one record type, the way a constructor belongs to one
variant type. `p.x` looks the field up and learns the type, so inference
needs no annotation and no extra machinery. *Alternative:* type-directed
disambiguation (OCaml) or row polymorphism. *Tradeoff:* two records cannot
both have a field called `x`, so `type point = {x:int}` and `type vec = {x:int}`
collide ("Field x is defined more than once"). Row polymorphism would allow
`fun r -> r.x` at any record with an `x`; here that function has one fixed
record type.

**References: a built-in `ref` and the value restriction (stretch 6).**
*Chose:* `ref`, `!`, `:=` and `;` as syntax plus a built-in type
constructor, and the classic syntactic-value rule for generalization, with
weak variables printed `'_a`. *Alternative:* the relaxed value restriction
(generalize variables that occur only covariantly), or no mutation at all.
*Tradeoff:* the simple rule is easy to state and to test and is sound, but
it rejects some programs that are fine, such as `let f = map id`, which is
monomorphic. I also made a discarded non-unit sequence element a warning
rather than an error, as OCaml does, which is the friendlier of two defensible
choices.

**Mutually recursive types: register names first (stretch 7).** *Chose:* a
`type ... and ...` group registers every name and arity, then checks the
bodies. *Alternative:* sort the group into strongly connected components, or
require definition before use. *Tradeoff:* the two-pass approach is a dozen
lines and handles any order, but it does no check for types that have no
finite values (`type t = T of t`), which are legal and merely useless.

**Parse errors: one message per Menhir state (stretch 8).** *Chose:*
Menhir's `.messages` file, compiled into a function. *Alternative:* a
hand-written classifier that looks at the failing token and the previous one.
*Tradeoff:* the message for each state is exact, and the build fails when the
grammar changes and a state has no message, which forces me to look at the
new states. The price is a large generated file that is awkward to review and
a regeneration workflow (in the first section of this document).

**Recovery: restart at column-1 `let` and `type` (stretch 9).** *Chose:*
split the token stream at top-level boundaries and parse each chunk alone.
*Alternative:* `error` productions in the grammar, or Menhir's incremental
API with repair. *Tradeoff:* it is independent of the grammar, can never
loop, and cannot mis-sync inside a chunk, but it needs a layout convention.
In a file that has an error, a nested `let` or `type` at column 1 is treated
as a new phrase, so the first error can be spurious. (My first version split
every file this way and rejected valid `let ... in` chains; recovery now runs
only after a whole-file parse fails. See "Bugs I hit".) Recovery
inside a chunk (several errors in one `let`) is not attempted.

**Color: only in the renderer (stretch 10).** *Chose:* the structured error
stays plain and the renderer takes a color mode (`auto`, `always`, `never`,
and `NO_COLOR`). *Alternative:* embed ANSI in the messages, or use a terminal
library. *Tradeoff:* tests of the plain text are unaffected and the LSP
reuses the same errors, but a message cannot highlight a word in its own text.

**REPL: linenoise (stretch 11).** *Chose:* the small `linenoise` package, only
when stdin is a terminal. *Alternative:* require `rlwrap`, or write raw
terminal handling. *Tradeoff:* editing and history for the price of a C
dependency; the interactive path has no automated test (see traceability).

**Core as the optimizer's private IR, lifted back (stretches 13 and 15).**
*Chose:* `Lower` to Core, `Optimize`, then `Lift` back to `Syntax` so both
backends stay on the AST they already understand. *Alternative:* make Core
the common input of the interpreter and the compiler (the textbook design),
and delete the lifting. *Tradeoff:* much less code changed and the two
backends need no knowledge of Core, but every `--opt` run pays for lowering
and lifting the prelude, and `--opt` shows no end-to-end win in my
measurements (see `docs/benchmarks.md`). The optimizer is correct, tested for
agreement, and not yet useful for speed.

**A stack VM that is slower than the interpreter (stretch 14).** *Chose:*
a stack machine with flat closures, a locals array per call, and
`SWITCH_*` instructions for simple matches. *Alternatives:* a register
machine, or "compile to OCaml closures", which usually beats both an AST
walker and a bytecode loop in OCaml. *Tradeoff:* the VM is a faithful second
implementation, which made it a good differential-testing partner (it exposed
three real defects in the VM and none in the interpreter; see "Bugs I hit"),
but it is slower than the interpreter because both are OCaml programs and the
VM pays for a second dispatch layer. The benchmark document has the numbers.

**Differential testing instead of golden VM output (stretches 14 to 18).**
*Chose:* run each program on four configurations (interpreter, interpreter
`--opt`, VM, VM `--opt`) and require identical stdout, status, and first error
line. *Alternative:* snapshot the bytecode. *Tradeoff:* the tests do not
break when the instruction set changes, and they catch semantic drift between
backends; they say nothing about whether the output is right, so the
interpreter's behavior is still pinned by its own tests.

**The language server: a small hand-written JSON-RPC layer (stretch 16).**
*Chose:* a separate library `minml_lsp` with its own framing, using only
`yojson`, full-document sync, and re-analysis of the whole text on every
change. *Alternative:* an LSP framework library, incremental sync, and a
cached typed AST. *Tradeoff:* about 400 lines I can read in one sitting and
no framework version to chase; but every keystroke re-checks the prelude and
the file (fast enough at this size), and hover is only available while the
document type-checks, because types come from a successful inference.

**The VS Code extension: a thin client (stretch 17).** *Chose:* a TextMate
grammar for colors and the language server for everything else. *Alternative:*
semantic tokens from the server, so highlighting is always right (for
example, a constructor versus a variable). *Tradeoff:* the grammar is a
regular expression approximation and would mis-color some corner cases, but
the extension is 40 lines of JavaScript and works without the server for
syntax highlighting. It is not published and is tested only for its static
files.

**Strings, guards, or/as-patterns, annotations, and decision trees: not in
the tag.** *What happened:* stretches 1 to 4 were each built on their own
branch from the `baseline-v1.0` tag, and each was set aside in a git stash
(`git stash list`) when the next one started. Stretch 5 and everything after
were built on the baseline too, so the stashed work was never merged or
reconciled with records, references, the VM, and the rest. Stretch 12
(decision trees) got a proposed type design and no implementation. *Choice
now:* ship the tree that is consistent and tested, and say so, instead of
merging four untested-together changes to the same grammar and checker on the
last day. *Tradeoff:* the language is smaller than planned. Core's `Match`
keeps ordinary patterns rather than a decision tree, and the VM carries
reserved string and character instructions that no surface syntax can
produce. Merging the stashes is the first thing I would do next, and the
differential suite is the safety net for it.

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
place, and a patched bisect_ppx reports 87.6%. The patch should not live only
on one machine. I would wait for an upstream release that understands
`Pexp_function`'s three arguments, then turn the 85% figure into a CI check.

**Reject function equality in the type checker.** `=` is typed
`'a -> 'a -> bool`, so `(fun x -> x) = (fun x -> x)` type-checks and then
fails at run time with an internal error that blames the type checker. A
real fix is an equality constraint on the type (OCaml's approach, with the
check done after inference) or a clear runtime error that does not claim a
checker bug. I left it because the cheap fix changes the type of `=`, and
that deserves its own phase.

**Merge the stashed stretches, and implement decision trees.** Strings,
guards, or/as-patterns, and annotations exist and are not in the tag. With
the four-way differential suite and the fuzzer in place, merging them is
mostly a conflict-resolution job, and decision trees can be checked against
`Exhaustive` as an oracle.

**Make `--opt` earn its keep.** The optimizer lowers and lifts the whole
prelude on every run and rewrites only small expressions, so it costs about
what it saves. I would optimize the prelude once, cache it, add copy
propagation, and compile the VM straight from Core.

**Make the VM competitive.** It is about 1.1x to 1.4x slower than the
interpreter now. Two costs are visible in the code: a fresh locals array per
call, and curried calls compiled as one frame per argument. A sliding locals
stack and a direct multi-argument call would help. (The 41-second sort I first
measured was not one of these: the frame-depth limit was a list length taken
on every call, see "Bugs I hit".)

**Hover while the file has an error.** The server only knows types when
inference succeeds, so one mistake removes every hover in the file. Keeping
the types of the declarations that did check would fix that, at the price of
a partial typed AST.

**An interpreter that fails cleanly on runaway recursion.** The VM has a
frame limit (1,000,000). The interpreter relies on the OCaml stack, so a
program that recurses forever with no tail call was still running after 40
seconds and had grown to 1.9 GB, while the VM stops the same program in 0.3 s. A depth counter in `Eval` would give both backends the same
"Stack overflow" error.
