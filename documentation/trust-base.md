# Trust Base

This note states what a `faial-drf` verdict in this fork claims, what it
trusts without checking, and where it is known to be incomplete. The
details live in the [DRF guide](../drf/README.md) and the
[inference guide](../inference/README.md); update this note when either
changes a verdict rule.

## What a pass claims

Without `--subgroup-size`, the CLI runs the upstream Faial pipeline. Its
DRF result is the upstream memory-access-protocol check. It is not a
subgroup-participation proof.

With `--subgroup-size N`, kernels that contain supported warp or matrix
operations take the subgroup route, and the report has three verdicts:

- `mem_drf`: no candidate pair of conflicting ordinary memory effects is
  reachable by two distinct symbolic threads in the same phase. Block
  barriers separate all threads of a block; warp barriers separate only
  threads of the same configured warp.
- `subgroup_uniformity`: every warp and matrix operation site is reached
  by the full warp.
- `drf_full`: passes only when both `mem_drf` and `subgroup_uniformity`
  pass.

A pass holds only under the extracted events and the supplied launch facts.

## What is never a pass

- Unknown, timeout, and unsupported results.
- Rejected kernels. An empty `kernels` list with a nonempty `rejected`
  list is not a DRF result.
- A `vacuous` result: with `--check-pre-sat` (or `--assume-delin`),
  inconsistent launch assumptions give `vacuous`, not DRF.
- A memory-only pass when participation fails.

## What the verdict trusts

These parts are not checked by the analysis. An error in any of them can
turn a racy kernel into a pass.

- **The CUDA translator.** `cu-to-json` (Clang-based) must give a faithful
  AST, including the parser-only shims in `cuda_include/`.
- **Source extraction.** `inference/` must record every memory access and
  every enclosing control condition. Unsupported forms must fail
  explicitly, not become empty helper bodies, and ordinary routing must
  keep every reachable device helper.
- **User-supplied facts.** `--block-dim`, `--grid-dim`, `--assume`,
  `--assume-launch`, and `--launch-contract` rows constrain the ordinary
  analysis. The subgroup analysis takes `--block-dim`, `--assume`,
  `--assume-launch`, and a row's block dimensions only; `--grid-dim` and a
  row's other facts reach it only through the loop fallback.
  `--check-pre-sat` detects inconsistent facts, not wrong ones.
- **The subgroup mapping.** The subgroup width comes from `--subgroup-size`
  with an x-contiguous CUDA thread mapping. It is never inferred from a
  source variable.
- **The solver and its encoding.** Z3's `unsat` answers and the OCaml
  encoding of each obligation are trusted.

## Known incompleteness

One known bug misses races:

- **Loops on the subgroup route (soundness bug).** Extraction never marks a
  site as repeating, so the loop-aware fallback never runs. A race between
  two iterations of a loop with a barrier is reported `drf_full: drf`; the
  ordinary route reports it. See the
  [DRF guide](../drf/README.md#known-soundness-bug-loops-on-the-subgroup-route).

The other gaps cause false alarms or explicit errors, not missed races; a
missed race is a bug.

- WMMA load/store footprints are recorded, but the memory check covers only
  ordinary source effects. Matrix-tile memory is not verified.
- The participation check covers full-warp use only. Unresolved control
  and call shapes are not assumed uniform. Masked shuffles and `__syncwarp`
  need a statically full mask.
- The pointer model resolves aliases with a known base and offset. It is not
  a general byte-layout or union model, and `__restrict__` adds no no-alias
  fact. Unresolved aliases that subgroup extraction needs are errors.
- Binder-scoped assumptions, `--stop-at` stages, and the Python/Z3 export
  are rejected for subgroup kernels with an explicit error.
