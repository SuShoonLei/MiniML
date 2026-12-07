# MiniML

A small statically typed functional language in the ML family, implemented in OCaml.

## Prerequisites

- OCaml 5.x
- dune 3.x
- ppx_expect, for tests

## Build

```sh
dune build
```

## Run

```sh
dune exec bin/main.exe -- run file.mml
```

Each top-level expression's value is printed on its own line. Errors go to
stderr. The exit status is non-zero when the file cannot be read, parsed, or
evaluated.

## Test

```sh
dune test
```
