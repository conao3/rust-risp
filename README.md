<p align="center"><img src="docs/assets/banner.png" alt="risp: A small Lisp interpreter written in Rust, with an interactive REPL" width="880"></p>

<p align="center"><strong>A small Lisp interpreter written in Rust, with an interactive REPL</strong></p>

<p align="center"><a href="LICENSE"><img src="https://img.shields.io/github/license/conao3/rust-risp" alt="License"></a> <a href="https://github.com/conao3/rust-risp/stargazers"><img src="https://img.shields.io/github/stars/conao3/rust-risp?style=flat" alt="GitHub stars"></a></p>

<p align="center"><a href="#installation">Installation</a> | <a href="#usage">Usage</a> | <a href="#license">License</a></p>

<h1>risp</h1>

A minimal Lisp interpreter written in Rust.

## Overview

risp is a lightweight Lisp implementation built from scratch in Rust. It provides an interactive REPL with command history and supports essential Lisp features including lambda expressions, arithmetic operations, and comparison predicates.

## Features

- Interactive REPL with multiline input, `;` comments, and persistent history
- Booleans, symbols, floating-point numbers, lists, and functions
- Lexically scoped lambdas, including closures that outlive the call that created them
- List data with `quote` (or `'`) and the `list` constructor
- Arithmetic: `+`, `-`, `*`, `/`; comparisons: `>`, `<`, `>=`, `<=`, `=`

## Installation

### From Source

```bash
git clone https://github.com/conao3/rust-risp.git
cd rust-risp
cargo build --release
```

The binary will be available at `target/release/risp`.

## Usage

Start the REPL:

```bash
cargo run
```

Example session:

```text
risp> (set make-adder
....>   (lambda (x) (lambda (y) (+ x y))))
;;=> Lambda {}
risp> (set add-ten (make-adder 10))
;;=> Lambda {}
risp> (add-ten 5) ; arguments are evaluated before a call
;;=> 15
risp> '(apple (pear plum))
;;=> (apple (pear plum))
risp> (list (+ 1 2) 'apple)
;;=> (3 apple)
```

The continuation prompt appears while a list or quote is unfinished. Press
Ctrl+C to cancel the submission or Ctrl+D to exit. Terminal sessions save
history to `history.txt` in the working directory; piped input does not.

```sh
printf '%s\n' '(+ 1 2 3)' '(if false 0 42)' | cargo run --quiet
```

### Language notes

- `(set name expression)` defines or replaces a binding in the current scope.
  Lambda arguments are evaluated in the caller's scope, but their bodies look
  up names in the scope where the lambda was defined.
- `(if test consequent alternative)` evaluates only the selected branch.
  Only `false` and the empty list are falsey.
- `(quote expression)` and `'expression` return unevaluated data.
  `(list expression ...)` evaluates each argument and collects the values.
  Use `'()` or `(list)` for the empty list; bare `()` is not a call.
  `list` reports an error when its result would nest more than 1024 levels deep.
- Arithmetic folds left from its first argument, and comparisons apply to
  consecutive pairs. Division by zero is an evaluation error.
- The reader and evaluator report errors for excessive nesting. This small
  interpreter does not optimize tail calls or garbage-collect captured scopes
  before a session ends.

## Project Structure

```
src/
  main.rs    - Entry point and REPL initialization
  lib.rs     - Module exports
  types.rs   - Core data types (RispExp, RispErr, RispEnv)
  parser.rs  - S-expression parser
  eval.rs    - Expression evaluator
  env.rs     - Environment and built-in functions
  repl.rs    - REPL implementation
```

## Contributing

Run `cargo fmt --all -- --check`, `cargo clippy --locked --all-targets -- -D warnings`,
and `cargo test --locked` before submitting a change. `make test` also runs the
unit and binary integration tests.

## License

Licensed under [Apache-2.0](LICENSE).

## Author

Naoya Yamashita ([@conao3](https://github.com/conao3))
