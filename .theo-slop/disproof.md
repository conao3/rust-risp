# Stage 2 independent review

Reviewed all six audit files at `106f21b3630f9519b014f3b199588ec8027c50bc`,
the seven Rust sources, CLI tests, README, workflow and action lock.
The single finding in `audit.json` survived. None were disproved or vetoed.

## S1 survived for long multiline lists

At `src/main.rs:35-40` each line extends the same buffer. Every call to
`read_all` in `src/parser.rs:94-104` creates fresh tokens and parses from
the beginning. For N one-line arguments the unfinished prefixes alone
contain N(N+1)/2 argument occurrences. Neither the CLI nor the reader
retains a parse position. The final successful parse adds another N.
EOF at `src/main.rs:60` can repeat an incomplete parse, but the benchmark
does not justify a separate EOF optimization. A deferred prefix may need
its first real parse there.

### Counterexample to the proposed implementation

In an xterm-compatible pseudo-terminal, send the following as **one**
bracketed paste and press Enter.

```lisp
(+ 1 ; note
2)
```

The original CLI printed `;;=> 3` immediately and saved one multiline
history entry. The exact Stage 1 scanner displayed `....> ` because it
discarded everything after the first semicolon, including the closing
parenthesis on the second line. Ctrl+C then lost the submission.
Reject that scanner as written.

A measurement variant iterated over `line.lines()` and scanned only the
prefix before the first semicolon **on each line**, matching
`tokenize_text`. It restored both the result and history. Only defer
when the unmatched opening count is positive and the prefix has encountered
no quote, unmatched close or opening beyond 128. In this subset atoms
cannot cause syntax errors and a list still lacks its terminator. Fall back
to the real parser for the rest of any uncertain submission. Preserve
the depth boundary in `parse_at`, including its distinction between a
deep empty list and a further nested expression.

Keep the decision private to the CLI. Preserve all five public modules
and every declaration in `api-surface.before.txt`, including `parse1`,
`read`, `read_all` and both error variants. Library callers expect an
immediate result. Evaluate no leading forms until parsing succeeds for
the entire submission. In particular, `eval_set_at` mutates the environment
and `repl_eval` provides no rollback.

### Independent checks

- Rust 1.100.1, locked release dependencies, both CLIs compiled with
  `rustc --edition=2018 -C opt-level=3` from memory. Used the Stage 1
  sum workload and timed fresh processes including pipes and exit. Each
  returned only `;;=> 2000` and a newline, empty stderr and success.
  After one warm-up, 12 alternating-order pairs gave a geometric mean
  of **67.78x**. The lower endpoint of the paired log-ratio 95% t interval
  was **61.36x** (11 degrees of freedom). Raw pairs are in disproof.json.
  This establishes no speedup for typical short input or quoted forms.
- All seven Stage 1 pipe comparisons matched, including malformed input,
  comments, quotes, depth fallback, EOF and a leading assignment. Baseline
  and corrected variant also matched across 100 seeded 30-line mixtures
  of delimiters, comments, atoms, assignments and whitespace (seed 29691).
- In the terminal, Ctrl+C after `(set x 2) (` restored the primary prompt,
  left x unbound and excluded the cancelled text from history. Ctrl+D
  after `(+ 1` printed the missing-close error once. Reset scanner state
  whenever pending input is cleared.
- On the unchanged checkout, `cargo test --locked` passed 17 unit and
  four CLI tests. The CLI tests use pipes and cannot establish paste
  behavior. No test or child sleeps were found. No timeout changes qualify.

## Separate CI lead

Retain the build step. After tests, `target/debug/risp` existed through
the integration test's `CARGO_BIN_EXE_risp` dependency. The subsequent
17 ms local build also produced `target/debug/librisp.rlib` and dependency
files absent after tests. No later workflow step uses them, but removing
that check has no demonstrated 1.5x workflow gain. This suggestion in
`ci-wins.md` is outside the audit finding count. No action lock change.
