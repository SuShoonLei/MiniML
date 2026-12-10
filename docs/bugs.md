# Bugs I hit

These are defects the implementation had, or still has, and the test or the
change that exposed them. The first group is from the baseline phases. The
second group is from the stretch work; entries marked **open** are not fixed.

**Arrow variables came out backwards.** The first printer built `left ^ " -> "
^ right`. OCaml evaluates the right operand of `^` first, so the first fresh
name was given to the variable on the right. `fun x -> x` printed `'b -> 'a`.
The printer now names the left side before it looks at the right. Locked by
the identity test in `test/infer.ml`.

**`let` was monomorphic.** The first generalization scanned the environment
and missed variables that should have been generic, so `let id = fun x -> x
in (id 1, id true)` failed. Level-based generalization replaced it. The
oracle in `test/infer.ml` still has to agree with the levels.

**`Hashtbl.hash` on a cyclic type.** A datatype node pointed at itself while
it was being built. Hashing that node looped, and the hash was not a stable
identity anyway. Constructor groups are keyed by an integer `id` allocated
when the node is created. `test/exhaustive.ml` builds a recursive `t` and
checks usefulness against an enumeration.

**A following line becomes an argument.** `let xs = Cons (1, Nil)` and, on
the next line, `length xs` is one expression: the list applied to `length`.
The grammar has no statement separator except `;;`. The integration programs
and the 1,000-line benchmark put `;;` between top-level phrases. The first
benchmark attempt type-checked the last binding's body as `999 x999` and
reported an unbound `x999`.

**`of t1 * t2` is one argument.** I first treated each star as another
argument of the constructor. Patterns and evaluation then disagreed about
`Node (l, x, r)`. The declaration is one tuple argument. `test/data.ml`
checks both the type and the value.

**Caret columns drifted in snapshots.** ppx_expect dedents the expected
string from the column of the closing `|}`, so a hand-counted underline was
a few spaces off. The snapshots were promoted from a real run, including the
`true` in `let y = 1 + true;;`, which sits at characters 13-17.

**`let rec` that does not use `rec`.** Dune's dev profile turns warning 39
into an error. A helper that was marked `rec` and never called itself failed
the build. The binding is an ordinary `let` now.

**Two records share `loc`, `name`, and `params`.** OCaml would not decide
whether a record was a `binding` or a `type_decl`. The call sites that
construct or match those records carry a type annotation.

**`print_int 42` looks like `42()`.** The built-in writes `42` and returns
`()`. The session then prints the value. `test/polish.ml` expects both.
Splitting them is listed in the design notes; the current output is
intentional.

**A 1,000-line file was "slow" because it did not type-check.** The timing
included a failed lookup. With `;;` after each `let vN = N`, inference of
1,000 lines is under 100 ms. `test/bench.ml` checks the limit.

**`min_int / -1` does not raise here.** The handlers around `a / b` and
`a mod b` catch `Division_by_zero` for the overflow case. On this machine
the division returns `min_int` and the remainder returns `0`. Zero is still
rejected before the division. `test/cover.ml` records the overflow result.

**bisect_ppx does not build on OCaml 5.4.** Installing 2.8.3 would downgrade
the compiler to 5.3. Upstream master matches `Pexp_function` as a list of
cases; on 5.4 that constructor has three arguments, and `Pexp_fun` is gone.
A local patch of `src/ppx/instrument.ml` was enough to measure coverage
(87.61% on the final tree). The patch is not part of this repository, and CI does not install
bisect_ppx.

# Found during the stretch work

**A valid program was rejected: recovery cut a `let ... in` chain in two.
(fixed)** Stretch 9 made the command line parse with `Parse.program_recovering`,
which splits the tokens at every `let` or `type` in column 1. A file such as
`let x = 1 in` / `let y = 2 in` / `x + y` has a `let` in column 1 on every
line, so the first chunk ended after `in` and the run reported "Expected an
expression" for a correct program. The baseline parser accepted it. The
splitter never ran into this because all test programs separate phrases with
`;;`. It showed up in the benchmark for N-queens, which is written as a
`let ... in` chain: all four configurations printed the same syntax error and
so "agreed", and the earlier table's 0.000 s session time for that row was not
a fast program but a failed parse. `program_recovering` now parses the whole token stream
first and uses the splitter only when that fails. `test/recovery.ml` has the
chain. With a real error in the file the splitter still cuts a column-1 chain
at the inner `let` and adds a spurious first error (also in that test); that
part is **open**.

**The VM took 41 seconds to sort 100,000 numbers. (fixed)** The frame-depth
check for the "Stack overflow" limit computed `List.length` of the frame list
on every call, so the cost of a call grew with the recursion depth. Sorting
with `take`, `drop`, and `length` recurses tens of thousands of frames deep. My first
write-up of the benchmark blamed allocation of locals arrays, which was wrong:
the number dropped to 2.7 s when the check used a counter. Found only because
the benchmark's own claim did not add up. `docs/benchmarks.md` has the
corrected figures; `test/regression.ml` keeps a test of the limit itself; nothing in
`dune test` checks the speed, so the benchmark is the check.

**A `let rec` group leaked a value on the VM stack. (fixed)** The patch phase
of a mutually recursive group emitted one `POP` for the whole group instead of
one after every `SET_FREE`, so every member after the first left a closure on
the VM's value stack. The differential tests in `test/regression.ml` (the
"three-way group" cases) compare the VM with the interpreter and exposed it.

**`Vm.run` raised on an empty chunk. (fixed)** `loc_at` read `locs.(0)` even
when the location table was empty, so a malformed chunk raised
`Invalid_argument` out of the VM instead of returning an internal error. Found
by the malformed-chunk cases in `test/regression.ml`. It now falls back to a
dummy location.

**Mutually recursive closures saw `()` instead of each other. (fixed)** In the
first VM, a closure copied its free variables before the other closure of the
group existed, so `even` called `odd` through a unit value and the run died
with "non-function applied". Closures are now all built first and then
patched. This is the bug the `SET_FREE` instruction exists for.

**`Switch_constr` took the wrong arm when a nested pattern failed. (fixed)**
`Cons (_, Nil)` was treated as irrefutable once its head matched. If the tail
was not `Nil`, the VM jumped to `MATCH_FAIL` instead of trying the next arm.
Merge sort on the VM broke; the interpreter did not. A switch is now used only
when every constructor argument is a variable, a wildcard, or a tuple of them.

**`!r.x` could not be parsed without a conflict. (fixed)** `!` and `.` compete
for the same operand: `!r.x` could be `(!r).x` or `!(r.x)`. The grammar was
restructured so that `!` applies to a projection, which makes it `!(r.x)`, and
Menhir reports no conflicts. The sequence `;` and record `;` needed the same
care: a field's right-hand side stops below `;`, so `{ x = 1; y = 2 }` is not
`1; y`. `;;` is a separate token.

**Hover answered with a type from the prelude. (fixed)** The type side table
for hover is built for the prelude and the user's file together. The server
did not filter by file, so a hover at a place where the user's file had no
expression (a keyword, or a line past the end) returned the type of whichever
prelude expression sat at that line and column; I saw `'a list` for line 9
of a two-line file. The server now keeps only spans from the user's file.
`test/lsp.ml` hovers every line of a one-line file and expects only line 0.

**The `^` operator was not routed. (stretch 1, not in the tag)** String
concatenation had a token and a typing rule, but `binop` had no case that
sent it anywhere. Found while checking the first string tests. The fix is in
the stash with the rest of stretch 1.

**bisect_ppx wrote no coverage file in the test sandbox. (tooling)** The
default output name is relative, and Dune runs the tests in a sandbox, so the
files were created and deleted. `BISECT_FILE` has to be an absolute path.

**Function equality passes the type checker. (open)** `=` has type
`'a -> 'a -> bool`, so `(fun x -> x) = (fun x -> x)` is accepted and then
fails at run time with "This is a type-checker bug: a primitive was used at
the wrong type". The error is located and nothing crashes, but the message is
wrong: the checker did not make a mistake. `test/regression.ml` records the
output on all four configurations.

**Unbounded recursion is slow to stop in the interpreter. (open)** The VM
stops `let rec f n = f (n + 1) + 1` with "Stack overflow" in 0.3 s. The
interpreter uses the OCaml stack; after 40 seconds it was still running and
had grown to 1.9 GB. I did not wait for it to finish. The documented contract
(a clean error, never a crash) is therefore met only in principle there.

**Hover disappears when the file has a type error. (open)** Types come from a
successful inference, so one mistake removes every hover in the file.
