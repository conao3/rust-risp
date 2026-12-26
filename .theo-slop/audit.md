# Stage 1 audit

The full review covers the seven Rust sources and tests/cli.rs listed in audit.json.
All 17 unit and four integration tests have observable failure conditions.
Ten warm runs pass all 210 test executions. See baseline.json for timings and
api-surface.before.txt for the public declarations.

## S1. Repeated parsing of incomplete submissions

At src/main.rs:37 each line triggers read_all on the full buffer. For a list
with one argument per line, the reader visits the first argument on every
continuation. Total token visits grow quadratically with line count. EOF at
src/main.rs:60 repeats the same parse when an incomplete buffer remains.
The measured case and provisional optimization are in 10wh.md.

Independent review should check prompt timing, cancellation, malformed input,
quotes, comment delimiters, nesting limits and EOF. A complete leading form
must have no side effects until the whole submission parses.

## Retain

- The depth unit test checks the exact boundary and preserved binding. The
  CLI stress test checks process survival and recovery after repeated errors.
- Public evaluator adapters initialize recursion depth or expose private
  environment operations. Absence of internal callers cannot establish that
  exported helpers are dead. The two test helpers differ in session lifetime.
- Comments explain recursion limits, reader contracts and scope ownership.
  Session-long retention of captured locals is documented in README.md.

No fixed sleeps, tautological tests, duplicate implementations, dead legacy
paths or confirmed correctness defects qualify for removal or repair.
