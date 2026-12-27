<p align="center"><img src="docs/assets/banner.png" alt="risp: A small Lisp interpreter written in Rust, with an interactive REPL" width="880"></p>

<p align="center"><strong>A small Lisp interpreter written in Rust, with an interactive REPL</strong></p>

<p align="center"><a href="LICENSE"><img src="https://img.shields.io/github/license/conao3/rust-risp" alt="License"></a> <a href="https://github.com/conao3/rust-risp/stargazers"><img src="https://img.shields.io/github/stars/conao3/rust-risp?style=flat" alt="GitHub stars"></a></p>

<p align="center"><a href="#quick-start">Quick Start</a> | <a href="#features">Features</a> | <a href="#language-notes">Language Notes</a> | <a href="#development">Development</a> | <a href="#license">License</a></p>

# risp

`risp` is a compact, from-scratch Lisp interpreter in Rust with a single dependency (`rustyline`), built for learning interpreter internals and experimenting in an interactive REPL.

## Quick Start

Build and launch the REPL from source:

```bash
git clone https://github.com/conao3/rust-risp.git
cd rust-risp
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

Or evaluate piped expressions non-interactively:

```sh
printf '%s
' '(+ 1 2 3)' '(if false 0 42)' | cargo run --quiet
```

The continuation prompt (`....>`) appears while a list or quote is unfinished. Press `Ctrl+C` to cancel input or `Ctrl+D` to exit. Interactive sessions save history to `history.txt` in the working directory; piped input does not.

## Features

- **Interactive REPL**: Multiline editing, `;` comments, and persistent history via `rustyline`.
- **Core data types**: Booleans, symbols, floating-point numbers, lists, and functions.
- **Lexical closures**: Lambdas capture their defining environment and outlive the enclosing call.
- **Quoting and list construction**: `quote` (or `'`) for unevaluated data and `list` for runtime list construction.
- **Arithmetic and comparisons**: `+`, `-`, `*`, `/`, `>`, `<`, `>=`, `<=`, and `=`.

## Language Notes

- `(set name expression)` defines or replaces a binding in the current scope. Lambda arguments evaluate in the caller's scope; bodies resolve names in the defining scope.
- `(if test consequent alternative)` evaluates only the chosen branch. Only `false` and the empty list are falsey.
- `(quote expression)` and `'expression` return unevaluated data; `(list expression ...)` evaluates each argument. Use `'()` or `(list)` for the empty list (`()` is not a call). Nesting past 1024 levels reports an error.
- Arithmetic folds left from the first argument, comparisons check consecutive pairs, and division by zero returns an evaluation error.
- The reader and evaluator guard against excessive nesting. Tail calls are not optimized and captured scopes are retained until session exit.

## Project Structure

```text
src/
  main.rs    - Entry point and REPL initialization
  lib.rs     - Module exports
  types.rs   - Core data types (RispExp, RispErr, RispEnv)
  parser.rs  - S-expression parser
  eval.rs    - Expression evaluator
  env.rs     - Environment and built-in functions
  repl.rs    - REPL implementation
```

## Development

```bash
cargo fmt --all -- --check
cargo clippy --locked --all-targets -- -D warnings
cargo test --locked
```

`make test` runs both unit and binary integration tests.

## License

Apache-2.0. See [LICENSE](LICENSE).
