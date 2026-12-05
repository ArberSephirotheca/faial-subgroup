# AGENTS.md

Build with `dune build @all` and test with `dune runtest`. The CUDA examples
need `cu-to-json` on `PATH`, built from `third_party/c-to-json` as the README
shows. CI (`.github/workflows/ci.yml`) runs the same checks and the lints in
`scripts/lint_repo.py`.

## Soundness

- Reproduce a false alarm or a missed race on real CUDA source before you
  change the analysis, and add that source to `examples/drf` with its
  expected exit code. A hand-built AST can guard the fix, but it does not
  show that the bug is real.
- Never weaken a test, an expected exit code, or a fixture to make CI pass.
  Fix the cause, or stop and report.
- Before you change routing or verdicts, read `drf/README.md` and
  `documentation/trust-base.md`: they list the soundness boundaries and the
  known soundness bug.

## Changes

- Keep each change to one goal. Changes stay in this fork.
- Open one PR for each change, and squash-merge it after CI passes. The
  commit body says why.
