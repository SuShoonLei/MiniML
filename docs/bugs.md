# Bugs I hit

These are defects the implementation had, or still has, and the test or the
change that exposed them.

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
A local patch of `src/ppx/instrument.ml` was enough to measure 87.18%
coverage. The patch is not part of this repository, and CI does not install
bisect_ppx.
