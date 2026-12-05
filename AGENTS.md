# AGENTS.md

Rules for coding agents in this repository. This is a fork of
[Faial](https://gitlab.com/umb-svl/faial) with the WarpDRF subgroup
extension. Changes stay in this fork; they are not sent upstream.

## Build and test

```bash
./configure.sh --create-switch                 # once: local switch from faial.opam.locked
opam exec --switch=. -- dune build @all
opam exec --switch=. -- dune runtest drf/test inference/test protocols/test
opam exec --switch=. -- dune runtest           # full suite
```

- The second `runtest` line is the CI gate (`.github/workflows/ci.yml`).
  Run it before each commit.
- The full suite also runs the CUDA examples and needs a working
  `cu-to-json` on `PATH`. Run it when a change touches source extraction,
  routing, or CLI output. Build the translator from the
  `third_party/c-to-json` submodule as the README shows; do not use another
  c-to-json version to judge example results.
- The launch-manifest suite needs the external evaluation archive; see
  [drf/README.md](drf/README.md#build-and-test).
- `dune build` regenerates `faial.opam` from `dune-project`. Commit both.

## Where things live

- `drf/` holds the DRF checker and the subgroup extension.
  [drf/README.md](drf/README.md) is the design map: routing, verdicts,
  assumptions, and limits. Read it before you change routing or verdicts,
  and update it in the same change.
- `inference/` extracts sources ([inference/README.md](inference/README.md)).
  `protocols/` holds shared expressions and the Z3 encoding.
- `third_party/c-to-json` is the CUDA translator, a submodule pinned to the
  `faial-subgroup-toolchain` branch of github.com/ArberSephirotheca/c-to-json.
- `examples/drf/` holds CUDA fixtures. `examples/drf/test.ml` lists each
  fixture with its flags and expected exit code.
- `documentation/` holds notes; [documentation/README.md](documentation/README.md)
  is the index.

## Soundness rules

- Unknown, timeout, unsupported, and rejected results are never a pass. Do
  not map them to DRF, and do not hide them from the report.
- A memory-only pass is not a WarpDRF proof. `drf_full` passes only when
  `mem_drf` and `subgroup_uniformity` both pass.
- Ordinary routing must keep every reachable device-helper definition.
  Lowering an isolated entry point can drop accesses and prove DRF wrongly.
- Do not weaken, skip, or delete assertions, tests, or fixtures to make CI
  pass. Fix the cause, or stop and report.
- Reproduce a false alarm or a missed race on the real CUDA source through
  `cu-to-json` before you change the analysis. A hand-built AST or
  obligation can guard the fix afterwards, but it does not show the problem
  is real.

## Changes

- Keep each change to one goal. Do not bundle unrelated refactors.
- Do not add environment-variable export hooks for evaluation runs. Add a
  CLI option, or keep the code in the evaluation repository.
- Commit titles use `area: summary` in the imperative, for example
  `drf: …`, `inference: …`, `subgroup: …`, `ci: …`. The body says why.
- Open one PR for each change, and squash-merge it after CI passes.
