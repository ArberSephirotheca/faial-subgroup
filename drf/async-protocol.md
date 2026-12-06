# Supplied async pipeline pilot

`faial-async` reads one JSON request from stdin and writes one JSON response to
stdout. A returned response exits zero, including semantic Violation or Unknown;
process/transport failures must not be confused with semantic results. Version 1
is a complete-candidate checker, not a native CUDA frontend, construction
preservation theorem or numerical kernel evaluator. Faial owns every semantic
decision; Rust constructs and transports candidates.

The request has exactly `schema_version: 1`, `contract: "faial.async-copy.v1"`,
`parameters` (named inclusive integer `min`/`max` ranges), `actors` (1..1024),
`resources`, `events`, `exit` and `timeout_ms` (1..10000 per query). A resource has
`name`, `space` (`global` or `shared`) and `bytes` (expression string). Distinct
resource names denote disjoint live allocations. This is a supplied premise,
not pointer-alias analysis. There must be 1..8 resources and 1..16 event families.
Parameter ranges must be nonempty; there may be at most eight parameters.

Every event has a unique `id`, `kind`, `iterations`, `guard` and `time`. Each
dynamic instance has generation `g` in `0..iterations` (exclusive upper bound)
and actor `t` in `0..actors`, restricted by the guard. Empty iteration domains
are legitimate behavior of the submitted program. Times order each actor's own
instructions; they never independently order different actors. Times may depend
on generation and parameters, not actor. Admission proves nonnegative iteration
counts/extents, nonnegative event times strictly before `exit`, and distinct
timestamps for distinct events of one actor.

Kinds and additional fields:

- `issue`: `source` and `destination`, each `{resource, offset, bytes}`. The
  source is global, destination shared, and widths are equal (4, 8 or 16 bytes).
  Both footprints remain outstanding until completion; issue order alone does
  not order one outstanding copy after another or before an ordinary access.
- `await`: `issue` identifies an issue family; `through` selects all its actual
  earlier issues with generation at most that expression, on the waiting actor.
  It completes both footprints and publishes them to that actor. A future token
  cannot be completed. This logical prefix model does not establish native
  `cp.async` commit-group correspondence.
- `read` / `write`: `access` is one footprint. These are ordinary synchronous
  accesses; their numerical values are not represented.
- `barrier`: no extra fields. Each admitted dynamic instance must have either
  every CTA actor or no actor. After proving this prerequisite, it orders shared
  memory released before the barrier to instructions after it. It does not
  complete a copy, order global memory, or publish an uncompleted footprint.

Expressions use Faial syntax, restricted to mathematical integers, addition,
subtraction, constant multiplication, positive constant division/remainder,
conditional expressions and ordinary Boolean comparisons/connectives. Division
and remainder are Euclidean, not a claim about negative C integer operands.
Extents, exit and iteration bounds depend only on parameters. No casts, arbitrary
functions, machine-width wraparound, variable divisors or unbound variables are
admitted. All JSON keys are exact, including rejection of duplicate keys.

The response always names four properties: `access_bounds` (including natural
alignment), `participation`, `memory_ordering`, and `finalization`. Conflicts
include the same issuing actor, different generations and ordinary/outstanding
interactions. Memory ordering is Unknown if bounds or participation are not
proved. Finalization separately requires every issued operation to have a
selecting completion wait before exit, even when its footprint has no conflict.
This establishes neither initialization values nor deadlock freedom/progress.
Missing effects or incorrect resource identities in a supplied model remain
correspondence premises; syntax validation cannot discover omitted source code.

The checker uses two symbolic access instances and existentially selects wait
and barrier generations. It does not enumerate actors or iterations. Full-CTA
barriers have uniform actor-local positions, so a valid inter-actor path can be
represented by one intervening barrier after the source release. Quantified
solver time is not guaranteed to remain small. Unknown/timeout/query-budget
exhaustion never establishes a property. Each response retains SMT queries,
outcomes, available witnesses, query/formula sizes and the per-query timeout.
At most 512 queries are attempted. Z3 and the formula construction are trusted;
there is no mechanized soundness theorem.

The existing synchronous analysis remains unchanged. Native inline PTX must be
retained before the existing `D_to_imp` unknown-assembly erasure before any native
async claim is added. Capture-only waits, mixed proxies, mbarrier phases and
transactions, WGMMA, tcgen05 and partial groups are outside this first contract.

Focused validation: `dune exec drf/test/test_async_protocol.exe`. The controls
cover the two-slot peer-consume pipeline, zero and large iteration domains,
missing waits, delayed buffer reuse, wrong logical generation, absent barrier
participants, same-issuer hazards, strict admission and a disjoint uncompleted
tail whose memory-ordering property passes while finalization fails.
