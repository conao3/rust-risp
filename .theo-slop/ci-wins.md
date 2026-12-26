# CI execution time

## One candidate for .github/workflows/ci.yml

Omitting the final cargo build --locked saves **0.293888622 seconds** in
one local execution. The preceding cargo test --locked builds the CLI
for tests/cli.rs via CARGO_BIN_EXE_risp. The build reports a finished dev
profile in 0.04 seconds with no compilation. No later step consumes the
standalone library artifact. Keep this step if checking dev artifact
generation independently is a release requirement.

The estimate covers the command only, including process startup. It excludes
runner queue time and makes no prediction about hosted runner overhead.
baseline.json records sequential wall times with dependencies fetched, an
initially empty target directory and the workflow's two job and thread limits.

There is no explicit Cargo cache. Restore and save costs on hosted runners
are unknown, so no cache saving is counted. Clippy checks all targets and
tests link and execute them. Neither Nix, single-job serialization nor
source-installed CI tools appear. Per-ref cancellation and a 20-minute
timeout are present. The sole action is actions/checkout@v7.0.1 and matches
actions.lock. No workflow or lockfile edits are required for this audit.
