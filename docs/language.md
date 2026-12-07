# MiniML language reference

Source files use the `.mml` suffix and UTF-8. A line may end in `\n` or `\r\n`.
Columns count Unicode code points, starting at 1. The end column of a span is
exclusive.

## Names

A name that starts with a lowercase letter is a value. A name that starts with
an uppercase letter is a constructor. A type variable is a quote and a
lowercase name, as in `'a`. Digits and `_` may follow the first character.
`not`, `int`, `bool`, and `unit` are ordinary names. `true` and `false` are
boolean literals. `mod` is an operator.

Comments are `(* ... *)` and may be nested.

## Programs

A file is a sequence of declarations. Two declarations that would otherwise
stick together as one expression are separated with `;;`. A `let` without
`;;` before the next phrase treats that phrase as part of its body, and
juxtaposition is application, so this is one expression:

```text
let n = 1
n + 2
```

Write `let n = 1;;` and then `n + 2`.

```text
decl ::= let [rec] binding {and binding}
       | type [tyvars] Ident = constructor {| constructor}
       | expr
```

`let f x y = e` binds `f` to a function of `x` and `y`. The parameters are
names, not patterns. `let fst (x, _) = x` is not legal; match on the pair
inside the body.

A constructor is `Name` or `Name of type {* type}`. Several types after `of`
are one tuple argument. The first constructor is not written with a leading
`|`.

```text
type 'a tree = Leaf | Node of 'a tree * 'a * 'a tree
type ('a, 'b) pair = Pair of 'a * 'b
```

Type arguments are written after the argument and before the name: `int list`.
A type with more than one parameter is written
`('a, 'b) pair`.

## Expressions

From tightest to loosest: application, `* / mod`, `+ -`, comparisons
(`= <> < <= > >=`), `&&`, `||`, the comma, then `if`, `fun`, `let`, and
`match`. Application and the arithmetic operators associate to the left.
`->` in types associates to the right. Unary minus is `-1` and `-x`.

```text
if e then e else e
fun x y -> e
let [rec] binding {and binding} in e
match e with [|] pattern -> e {| pattern -> e}
(e, e, ...)
()
```

A bar after a `match` arm belongs to the nearest `match`. Parentheses select
an outer one.

`&&` and `||` evaluate the right operand only when the left one does not
decide the result.

## Patterns

```text
_ | name | integer | true | false
| Name | Name pattern
| (pattern, pattern, ...)
```

A variable may occur once in a pattern. `_` and a variable match any value.
Constructor patterns use the constructor's declared arity.

## Types

The built-in types are `int`, `bool`, `unit`, `a -> b`, and `a * b`. A user
type may be parametric and recursive. The checker infers a principal type.
No annotation syntax is required, and none is accepted.

`let` generalizes. A variable bound by `fun` or by a function parameter does
not. `let rec` gives the name a monomorphic type while the body is checked,
then generalizes. Each use of a polymorphic name gets fresh type variables.

A program is rejected when a name, constructor, or type is unbound, a type
constructor has the wrong number of arguments, a constructor name is repeated,
a pattern binds a variable twice, or unification fails. Unification fails on
a mismatch and on an occurs-check cycle (`fun x -> x x`).

Printed type variables are `'a`, `'b`, `'c`, in the order the printer first
meets them, left to right.

## The prelude

`run`, `check`, and the REPL load `src/prelude.mml` first. It defines

- `'a list` as `Nil | Cons of 'a * 'a list`
- `'a option` as `None | Some of 'a`
- `map`, `filter`, `fold_left`, `fold_right`, `length`, `append`, `rev`
- `fst`, `snd`, `not`

`print_int : int -> unit` and `print_bool : bool -> unit` are built-ins.
They write the value and return `()`. The REPL then prints that `()`, so
`print_int 42;;` shows `42` followed by `()`.

A library call such as `Infer.program` does not load the prelude unless the
caller passes the prelude and asks for the built-ins. That keeps a test free
to declare its own `'a list`.

## Evaluation

Evaluation is call-by-value, left to right. A function is a closure. `let rec`
builds recursive closures. The body of a function, either branch of `if`, the
chosen `match` arm, and the body of `let` run in tail position, so a long
tail-recursive loop does not grow the stack.

Integers are 63-bit OCaml integers. Division or `mod` by zero is a located
runtime error. A match that fails at run time raises `Match_failure` at the
`match`. Applying a non-function, or using a constructor with the wrong
arity, is reported as an internal error: those states mean the type checker
accepted a program it should have rejected.

A non-exhaustive match is a warning, and the warning includes one concrete
missing pattern. With `--strict` that warning is an error and the program is
not evaluated. A redundant arm is a warning either way.

Input nested about 10,000 expressions deep is accepted when the parser and
checker can handle it. If the OCaml stack overflows, the library reports
"Nesting too deep" instead of an uncaught exception.

## Errors

An error names the file, the line, and a column range, reprints the source
line, and underlines the span. A type mismatch states the actual type and the
expected type. An unbound name is followed by "Did you mean ...?" when a
known name is within a small edit distance.
