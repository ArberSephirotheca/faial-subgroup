# DRF analysis

The memory checker of Faial and the WarpDRF subgroup extension. The CLI entry
point is `bin/main.ml`; routing and orchestration are in `bin/app.ml`. Tests
pin the behavior; this note keeps only what the code and the tests cannot say.

## Soundness boundaries

- Ordinary routing lowers each entry point together with every reachable
  device helper. Lowering an entry point alone can drop the helper's
  accesses and prove DRF wrongly.
- Binder-scoped assumptions are rejected for subgroup kernels: a loop-local
  fact cannot serve as a precondition of the whole kernel.
- A value that is equal within a warp can differ between warps. Only
  memory-global values are shared between the two symbolic threads; locals
  and warp-owned values keep one name per thread.
- A subgroup pass says nothing about WMMA tile memory: matrix footprints are
  kept, but only ordinary accesses get memory obligations.
- With `--json`, an empty `kernels` list next to a nonempty `rejected` list
  is not a DRF result, and the exit code is 0 anyway (text mode exits 1).
- Launch deduplication can rename kernels relative to an older manifest.

## Known soundness bug: loops on the subgroup route

A repeated barrier should be refused by the per-site encoding
(`lib/memory_event.ml`) and handed to the aligned loop protocol. Extraction
never marks a site as repeating (`may_repeat` stays false), so neither
happens. A race between two iterations of a loop with a barrier is reported
`drf_full: drf` on the subgroup route, while the ordinary route reports it.

## Launch contracts

`--launch-contract ROW` supplies facts; it never replaces a solver result.
Only the ordinary analysis receives the row's precondition and integral
parameters. The subgroup analysis receives only the row's block dimensions,
and the loop fallback receives its parameters. The rows come from
`family_seeds` in `lib/launch_contract_generator.ml`.
