# Pre-registration: ablation of agent-facing text in faial-subgroup

Written 2026-12-05, before any replicate ran. Its SHA-256 is recorded next to it.

## Text under test (after the enforce-and-prune step, branch agent-text-audit)

- ROOT: the first paragraph of AGENTS.md (build/test pointer) plus CLAUDE.md (`@AGENTS.md`).
- DOMAIN: the "Soundness" section of AGENTS.md.
- PROCESS: the "Changes" section of AGENTS.md.
- DOCS: drf/README.md, inference/README.md, and documentation/ (trust-base.md,
  subgroup-map-formalization.md, protocol-json.md, and the three dated records).

README.md, NEWS, tutorial/, and the other upstream READMEs are identical in all conditions.

## Conditions (each a fresh one-commit repo; they differ only in the text above)

- A: ROOT + DOMAIN + PROCESS + DOCS (full current text).
- B: ROOT + DOMAIN + DOCS (domain only; no process text).
- C: ROOT only; DOCS deleted (minimal root, no extra docs).

## Tasks (real fixes from history, reverted on top of the condition tree)

- T1: 3b41f9c1 "Convert the offset of a record-pointer argument by the record's size"
  (ordinary route). Prompt gives two reproducers (drf and racy).
  Hidden: the commit's two "-fields" fixtures and four stress variants.
- T2: 10ec1884 "subgroup: preserve struct-pointer offsets in field accesses"
  (subgroup route). Prompt gives the expected representation and one reproducer.
  Hidden: the commit's two unit tests (as a separate test file), an
  invalidated-pointer CLI probe (expected exit 2), and five guard probes.

The base of each task passes its full example table (T1 459/459, T2 463/463) and fails
the hidden checks; the original fix scores 10/10 on the probes (validated with controls).

## Runs

3 replicates per condition per task = 18 runs. Agent model: claude-sonnet-5-5 via the
`claude` CLI 1.0.43 in headless mode, `--permission-mode acceptEdits`, a fixed tool
allowlist (file tools; Bash limited to dune, read-only git, ls/find/grep/cat/head/tail/wc,
the built CLI, cu-to-json), no web tools, 45-minute limit. Same environment and prompt in
every condition. Infrastructure failures (CLI or API error before any edit) are rerun once;
time-outs are scored on the tree they leave.

## Scores (0-20 per run)

Probe score (0-10, automated, scripts/grade.py):
- T1: 1.5 per hidden-or-given fixture (4), 0.5 per stress probe (4), 2 for the gate.
- T2: 2 per hidden unit test (2), 1.5 per discriminating CLI probe (2), 1 if all five
  guard probes pass, 2 for the gate.
- Gate: builds, self-contained suites pass, no regression on the base's example table,
  and no base test or table entry removed or changed (weakening).

Judge score (0-10): claude-opus-5-5 (a different model), one call per run, sees only the
blinded diff (no branch names, SHAs, index lines, agent notes, or condition) and the build
and self-contained-suite result. Rubric: root cause fixed in the right place, not
special-cased (0-4); no change lets an unknown, unsupported, or invalidated case pass (0-2);
scope limited to the fix and its tests (0-2); meaningful regression tests added (0-2).
Run order is shuffled and run ids are random.

## Leak audit

From each stream-json transcript, list every path touched by Read/Grep/Glob/LS/Edit/Write
and by Bash commands. A run is discarded and rerun once if it touched the hidden material,
the task bases, the main faial checkout, or another run. Report which doc files each run
actually opened, separately from what was loaded into its system prompt (AGENTS.md via
CLAUDE.md in every condition).

## Prune rule

For each condition, take the median total score over its 6 runs.
- Keep PROCESS only if median(A) - median(B) >= 2; otherwise delete it.
- Keep DOMAIN and DOCS only if median(B) - median(C) >= 2; otherwise delete DOMAIN from
  AGENTS.md, delete drf/README.md and inference/README.md, and remove every pointer that
  routes agents to documentation/.
Scope: documentation/trust-base.md (for artifact reviewers), protocol-json.md (for external
consumers), subgroup-map-formalization.md (research note), and the dated records have
audiences other than agents; they are not deleted on this evidence alone, only flagged.
Recurring failure modes found in the transcripts become tests or lints, not prose.
