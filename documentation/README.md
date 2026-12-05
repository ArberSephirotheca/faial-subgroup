# Faial Documentation

The directory holds conceptual notes for Faial implementation work. The notes
explain analysis intent and formal boundaries rather than command-line usage.
The implementation maps are [drf/README.md](../drf/README.md) and
[inference/README.md](../inference/README.md).

Current notes (keep these in step with the code):

- `trust-base.md` states what a `faial-drf` verdict claims, what it trusts
  without checking, and where it is known to be incomplete.
- `subgroup-map-formalization.md` formalizes the local subgroup/matrix DRF
  extension in MAP-style notation and compares it with the supplied FaialAA
  paper.
- `protocol-json.md` describes the JSON form of the MAP kernel that
  `faial-drf --export-protocol` writes for tools that consume the protocol.

Dated records (they describe one point in time; do not update them to match
later code):

- `upstream-parity-recovery.md` (2026-09-11) compares each archived manifest
  entry after the upstream port and supersedes the port report below.
- `upstream-port-verification.md` (2026-09-11) records the upstream API port,
  test results, corpus comparisons, and the limitations at that time.
  `upstream-port-verification.json` is its generated summary.
- `ggml-cuda-alarm-investigation.md` classifies the remaining subgroup
  campaign alarms, gives concrete source-level counterexamples, proves the
  false alarms, and distinguishes the subgroup ordering assumption from the
  strict CUDA portability boundary exposed by `mm_ids_helper`.
