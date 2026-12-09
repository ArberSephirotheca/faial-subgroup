# Trust Base

This note states what a `faial-drf` verdict in this fork claims, what it
trusts without checking, and where it is known to be incomplete. Tests pin
the behavior; update this note when a change alters a verdict rule.

## What a pass claims

Without `--subgroup-size`, the CLI runs the upstream Faial pipeline. Its
DRF result is the upstream memory-access-protocol check. It is not a
subgroup-participation proof. A GLSL or WGSL subgroup barrier orders only
two threads of one workgroup with equal `gl_SubgroupID`: such a kernel is
checked once for those pairs, with the barrier, and once for the other
pairs, without it. A subgroup barrier under a condition or loop that can
differ inside a subgroup (one that mentions a name other than a kernel
parameter, a block variable, or a subgroup id, size, or count) is erased,
because Vulkan orders only the invocations that execute it.

The ordinary check compares two threads of one block. `--grid-level`
compares two threads of different blocks instead, over global memory only,
and `--all-levels` does both. A DRF result says nothing about the pairs that
its mode did not compare: by default, a race between blocks is not checked.

With `--subgroup-size N`, CUDA kernels that contain supported warp or
matrix operations, and GLSL entry points that reach a subgroup barrier or
a subgroup collective (directly or through a helper), take the subgroup
route, and the report has three verdicts:

- `mem_drf`: no candidate pair of conflicting ordinary memory effects is
  reachable by two distinct symbolic threads in the same phase. Block
  barriers separate all threads of a block; warp barriers separate only
  threads of the same configured warp.
- `subgroup_uniformity`: every warp and matrix operation site is reached
  by the full warp. A CUDA site that part of a warp reaches is
  `undefined_behavior`; a GLSL site is `partial_participation` (see
  "Subgroups in GLSL" below).
- `drf_full`: passes only when both `mem_drf` and `subgroup_uniformity`
  pass. With a memory pass and a GLSL site that part of a subgroup reaches,
  it is `partial_participation`, which is not a pass (exit code 1).

A GLSL kernel without subgroup barriers or collectives keeps the ordinary
route under `--subgroup-size`; WGSL has no subgroup route.

A pass holds only under the extracted events and the supplied launch facts.

## What is never a pass

- Unknown, timeout, and unsupported results.
- Rejected kernels. An empty `kernels` list with a nonempty `rejected`
  list is not a DRF result. With `--json` the run exits 0 when it
  completes, whatever the verdicts; read `kernels` and `rejected`, not the
  exit status.
- A `vacuous` result: with `--check-pre-sat` (or `--assume-delin`),
  inconsistent launch assumptions give `vacuous`, not DRF.
- A memory-only pass when participation fails.

## What the verdict trusts

These parts are not checked by the analysis. An error in any of them can
turn a racy kernel into a pass.

- **The CUDA translator.** `cu-to-json` (Clang-based) must give a faithful
  AST, including the parser-only shims in `cuda_include/`.
- **The GLSL front end.** `glsl-to-json` (the pinned glslang, Vulkan GLSL
  rules, compute shaders only) must give a faithful AST, and
  `inference/lib/g_to_w.ml` must map it soundly onto the WGSL pipeline.
  Vectors, structs, matrices, and small arrays in locals, parameters, and
  uniforms are split into scalar leaves; a helper that returns one becomes
  one function per leaf. Each buffer block member is memory (a non-array
  member is a one-cell array), each uniform leaf a kernel parameter named
  by its path (`outp.sizes[0].x`, a name `--assume` accepts), and an
  image or texture an array indexed by its coordinate. Every access to a
  memory global carries the global's array dimensions: a component of an
  element stands for the whole element. A private global (a module-scope
  variable that is not memory) is a local of each function that uses it,
  so after a call the caller's copy of one that a helper uses is unknown.
  Built-in ids become the thread and block variables, and a `switch`
  becomes a chain of `if`s with fall-through. Distinct bindings are taken
  not to alias.
- **Cooperative matrices (GLSL).** A matrix value is an unknown scalar.
  `coopMatLoad` reads every element of the tile in every invocation of the
  subgroup. `coopMatStore` writes each element in one invocation: the one
  whose lane equals an unknown function of the element (one function for
  each call site). A row of a row-major tile with C columns of b-bit
  components covers ceil(C * b / B) array elements of B bits from
  `element + row * stride`; a column-major tile swaps rows and columns. The
  offset and stride are taken to be uniform in the subgroup, as Vulkan
  requires.
- **The subgroup built-ins (GLSL).** Each is a per-thread variable with no
  known value. The checker assumes only what Vulkan guarantees: a lane is
  below the subgroup size, a subgroup id is below the number of subgroups,
  the threads of a workgroup agree on that number, and two threads of one
  workgroup with the same subgroup id see one subgroup size and have
  different lanes.
- **Subgroups in GLSL.** On the subgroup route (`--subgroup-size N`) the
  target is Vulkan's: two invocations of one workgroup are in one subgroup
  exactly when their `gl_SubgroupID` is equal, with the facts above about
  the built-ins and `gl_SubgroupSize == N`; nothing links a subgroup to the
  thread index, so `gl_LocalInvocationID.x / N` is not a subgroup id.
  `inference/lib/w_subgroup_source.ml` extracts the kernel from W_lang: it
  inlines helpers and gives each local its value as an expression of the
  inputs, an unknown where it cannot. A collective (reduction, scan, vote,
  ballot, broadcast, shuffle, and the others as opaque collectives) and a
  subgroup barrier act on the invocations that reach them, as the GLSL
  subgroup extensions define. A site whose control is not proven uniform in
  the subgroup, by name (block variables, kernel parameters, subgroup id,
  size, and count, and values computed from them) or by the solver over the
  facts above, is `partial_participation`: defined, but over part of the
  subgroup, so likely a bug. Such a collective's result, every collective's
  value for memory, and every gather's or scan's result are unknown; a
  reduction, vote, or ballot that the whole subgroup reaches is uniform in
  it. A subgroup barrier orders only invocations that both reach it. When a
  memory-ordering barrier sits under a condition, after a return, or in a
  loop, the memory check runs on the protocol instead, split by
  `gl_SubgroupID` as without `--subgroup-size`; otherwise a memory pass
  needs both the phase obligations and that protocol check to pass. Two
  atomics do not race.
- **Subgroups in CUDA.** On the subgroup route a memory pass needs two
  checks to agree: the phase obligations that `inference/lib/subgroup_source.ml`
  collects around the warp sites, and the Faial protocol of the kernel, the
  one the ordinary route checks. The protocol checks the pairs of threads in
  one warp with each full-mask `__syncwarp` as a barrier, and the other
  pairs without it. A mask is full when the call has none, when it is a
  literal with the low 32 bits set, or when it is a `const` variable that
  such a literal initializes.
- **The workgroup size.** A fixed GLSL `local_size` or WGSL
  `@workgroup_size` is the launch's block size unless `--block-dim` is given.
  A GLSL size given by specialization constants is chosen at pipeline
  creation, so it takes the launch facts like a CUDA kernel.
- **Source extraction.** `inference/` must record every memory access and
  every enclosing control condition. Unsupported forms must fail
  explicitly, not become empty helper bodies, and ordinary routing must
  keep every reachable device helper.
- **Aligned block barriers.** The phase analysis checks the pairs of
  threads that take the same side of each condition around a block
  barrier. CUDA and GLSL make a block barrier that only part of the block
  reaches undefined, so a program that does this is outside the claim.
- **Integer arithmetic.** Values are mathematical integers. A sum of
  32-bit values with an unsigned difference or a conversion to `unsigned`
  in it is computed exactly and, when it is negative, wraps once at 2^32,
  the width of CUDA's `unsigned`: `threadIdx.x - 1` is `2^32 - 1` for
  thread 0, `threadIdx.x - 2 + 2` is `threadIdx.x`, `threadIdx.x + off`
  with `int off = -1` is `threadIdx.x - 1`, and `(unsigned)(-1)` is
  `2^32 - 1`. Converted to `int`, such a sum is the exact signed value
  (`(int)(threadIdx.x - 1 - 1)` is `-2` for thread 0). Any other overflow
  (of a sum or a product past 2^32, of a signed value, of a conversion to
  `int`, or of a 64-bit type) is taken not to happen. A race that needs
  such an overflow is outside the claim.
- **Same-value stores.** Two stores of the same integer literal, also into
  a float element, are taken not to conflict, on every route; the CUDA and
  Vulkan memory models still count them as a data race. A float literal
  such as `1.0f` carries no value, so two such stores conflict.
- **User-supplied facts.** `--block-dim`, `--grid-dim`, `--assume`,
  `--assume-launch`, and `--launch-contract` rows constrain the ordinary
  analysis. The subgroup analysis takes `--block-dim`, `--assume`,
  `--assume-launch`, and a row's block dimensions only; `--grid-dim` and a
  row's other facts reach it only through the loop fallback.
  `--check-pre-sat` detects inconsistent facts, not wrong ones.
- **The subgroup mapping.** The subgroup width comes from `--subgroup-size`
  and is never inferred from a source variable. Warps follow CUDA's rule:
  runs of consecutive linear thread ids
  `x + blockDim.x * (y + blockDim.y * z)`. The simpler rule (equal `y` and
  `z`, equal `x / width`) is used only when the block size of the analysis
  is concrete and `blockDim.x` is a multiple of the width or
  `blockDim.y = blockDim.z = 1`. The block size itself is a launch fact.
- **The solver and its encoding.** Z3's `unsat` answers and the OCaml
  encoding of each obligation are trusted.

## Known incompleteness

The gaps below cause false alarms or explicit errors, not missed races; a
missed race is a bug. Builds before 2026-12-05 had one: extraction never
marked a loop site as repeating, so on the subgroup route a race between two
iterations of a loop with a barrier was reported `drf_full: drf`. Builds
before 2026-12-06 had another: the subgroup route used the simpler warp rule
for every block size, so in a block such as (48, 2) or (16, 2) it could miss
a race or a warp operation that only part of a warp reaches. Check
subgroup-route results from those builds again. WGSL runs before the GLSL
front end used the default block size (1024 threads) instead of the entry
point's `@workgroup_size` when `--block-dim` was absent. Builds before 2026-12-06 also
read an inlined helper's return value at the variable's declaration, not
after its last assignment, on every route: with `int r = g; r = 0;
return r;` a race through the returned index went unreported. The GLSL
front end of PRs #17 and #19 kept the caller's copy of a private global
across a call to a helper that changed it, so a race through that global
went unreported. Builds before PR #27 (2026-12-06) lost an assignment made in
a loop, also in an inlined helper, on every route: the code after the loop
read the variable's value from before the loop (`c = 0; for (..) c = i;
if (c > 2) y[0] = t;` was DRF). Builds before PR #28 took the values of a
loop that multiplies or divides its variable to be the powers of the step,
so a loop from a start that is not one missed values: `for (s = 6; s > 0;
s >>= 1)` never had `s == 3`, nor did a halving loop from `blockDim.x / 2`
with 48 threads. Builds before PR #29 left no access for a member reached
through an address computed from a name: a store or read of `(r + i)->a`,
`(*r).a`, or `(&r[i])->a`. A store to a member of an address faial cannot
name, `(c ? r : q)->a`, is now rejected (`unnamed-store-target`). Builds
before PR #30 took a value loaded from a shared array to be the same in two
blocks, so with `--grid-level` a race through an index that uses it, such as
`y[blockIdx.x + s]`, went unreported. Builds before PR #31 did not wrap an
unsigned difference: with 1002 threads `threadIdx.x - 1 >= 1000` was false for
thread 0, so a race between threads 0 and 1001 went unreported (and
`threadIdx.x - 1 < 1` gave a false alarm). Every build before PR #33 took a
helper's value from its final `return` even when an earlier `return` in a
branch or loop could run first, on every route: `if (n > 3) return 0;
return 1;` always gave 1, as did ExecuTorch's `safe_idx` its last component.
PR #27 made one case of this visible: an early return in a loop, whose value
had been unknown by accident. Builds before PR #35 gave a wrong value to a
variable that a loop steps by a fixed amount, on every route: the steps
after a `continue` and the iterations after a `break` counted; a decreasing
loop counted its iterations from the wrong end, so `for (i = 9; i >= 0; i--)
c++;` left `c == 1`; after a loop that multiplies or divides its variable
the stepped variable kept its value from before the loop; and `c = 10 - c`
counted as `c -= 10`, `c += i` as a step by a constant `i`, and `c += 1`
as the step of `c` even when the body also set `c = 0`. Builds before PR #38
had three more, on every route: a loop variable declared before the loop
kept its value from before the loop after it (`int k = tid; for (; k < 64;
k++) {}` left `k == tid`); if-conversion assigned the merged variables one
after another, so a later merge read an earlier one's new value
(`if (t < n) { n = n >> 2; c = 1; }` set `c` only where `t < n >> 2`); and
PR #35 took `x >>= 1` of a negative `x` to round toward zero. On the CUDA
subgroup route, builds before PR #39 took a memory-ordering barrier under a
condition that is uniform in the warp but can be false to separate the
phases before and after it: `if (c) __syncwarp();` with a parameter `c`
hid a race on the side where `c` is false. Such a barrier now sends the
memory check to the protocol, which follows each side.
Builds before PR #40 had five more on the ordinary route: an unsigned
difference converted to `int` stayed positive (`int l = threadIdx.x - 1;`
was `2^32 - 1`, not `-1`, for thread 0) and a sum did not undo its wrap
(`threadIdx.x - 2 + 2`); a CUDA switch whose cases end in `return` (or
fall through) ran every case one after another, so a later assignment
overwrote an earlier one and the first `return` gave the value; a loop
bound that the body changes was read once (`for (i = 0; i < m; i++) m -=
1;`); a `return;` in a helper became an assertion that also guarded the
caller's code after the call; and a store through a C++ reference, a local
`T &r = y[i];` or a reference parameter, went to a copy. After a call, an
argument bound to a mutable reference parameter is now written back (an
array element gets a store, a local becomes unknown); a mutable local
reference bound to memory, a const one in a function with a barrier, and a
reference parameter that a function with a barrier assigns, are rejected:
the report names the kernel as unsupported.
Builds before PR #41 had more on the ordinary route: a negative `int`
added to an unsigned value (`threadIdx.x + off` with `off == -1`) went past
2^32, as the conversion wrapped and the sum did not, and two unsigned
differences in a row (`(int)(threadIdx.x - 1 - 1)`) kept one wrap; an
assignment before a loop with no init became the loop's init even when it
reads the loop variable (`i = i - 2; for (; i < 4; i++)`), so it ran twice;
a loop variable that the body assigns under a condition kept its range and
its exit value (`for (i = 0; i < 10; i++) if (i == 2) i = 20;`); and a
store through a member, a method or an address went to a copy: a
reference parameter bound to a member of an element (`set(r[0].a, v)`), a
method called on an element (`r[0].put(v)`, also on a member of one), a
method called through a pointer (`r->put(v)` was dropped), a method on a
local, and a function that takes the address of a local (`zero(&i)`). After
the call, the element is now written (unless the method is const) and the
local is unknown. A pointer to a local kept in a variable that the code
stores through or copies (a read through it gives an unknown value), a
pointer into an element's member (`unsigned *p = &r[0].a;`, a member
array, a sub-struct), and a store to a reference parameter's member or to
a method's object in a function with a barrier, are rejected.
Builds before PR #42 gave a postfix `++` or `--` whose value is used
(`y[i--]`, `while (i-- > 0)`) the new value, not the old one, on the CUDA
routes: `cu-to-json` did not say which form it is. The translator pinned in
`third_party/c-to-json` now marks every `++` and `--` as postfix or not, and
Faial refuses the output of an older translator, which would bring the bug
back (`scripts/build_translator.sh` builds the pinned one).
Builds before PR #46 read a static local, which all threads share, as one
variable per thread, so a race through it went unreported. A kernel that
writes one (a store, an increment, a method call on it, or its address
taken) is now rejected; a static local that is only read, such as a lookup
table, is accepted, and an atomic on one is an atomic on one shared cell.
Builds before PR #47 read a declaration that carries a documentation
comment (`/** ... */ __device__ void put(int *p, int v);`) as a function
with an empty body, so a call to a function defined elsewhere did nothing
and a race through it went unreported; such a call is now rejected as a
missing function body, as one without the comment was.
On the CUDA subgroup route, builds before PR #48 took the memory verdict
from the source collector alone, unless a barrier sat under a condition or
in a loop. That collector keeps one copy of a loop variable for both
threads, so after `__syncwarp(); for (i = 0; i < 2; i++) y[threadIdx.x + i]
= ...;` it compared two threads in the same iteration only; it reads
unsigned arithmetic as signed; and it does not see a callee's store through
a pointer or a reference. A pass now needs the protocol to agree, as on the
GLSL route. On every route, builds from PR #41 to PR #47 read
`(unsigned)((int)(threadIdx.x - 1)) + blockDim.x` without its wrap, at
`2^32 - 1 + blockDim.x` for thread 0.
Builds before PR #51 ran, for every thread, each effect other than a
memory access of an operand that `&&`, `||` or `?:` can skip. After
`if (threadIdx.x == 1 && i++ == 0) {}` every thread had `i == 1`, so a race
through `y[i + threadIdx.x]` went unreported; a call in such an operand
ran for every thread, which is a false alarm for a store in the callee;
and a call with no value in an arm of `?:` ran for no thread, so its
accesses were lost. They also read the first operand again after the
skipped one ran: in `i < 3 && i++ >= 0` the second reading saw the new `i`.

- GLSL: an operation that is neither modeled nor known to be free of memory
  effects is rejected with exit code 2, as is a `break` nested inside a
  `switch` case other than at its end. A cooperative matrix whose size is a
  specialization constant, an NV matrix, and the matrix operations other
  than load, store, and multiply-add are rejected the same way. A tile
  that covers part of an array element counts as covering all of it, and
  nothing links the number of subgroups to the workgroup size: a shader
  that relies on one subgroup size needs `--assume` (for example
  `gl_NumSubgroups == 4`) or raises false alarms. A
  component of a memory element counts as the whole element, and an image
  read through sampling counts at an unknown coordinate; both can raise
  false alarms. An `out` or `inout` argument is unknown after the call, and
  so is a private global that a helper uses; a helper sees an unknown
  value in a private global that its caller set. Every subgroup operation,
  scalar or vector, of any element type, gives an unknown value (a new one
  each time a collective runs), and memory barriers order nothing. A
  subgroup barrier under a condition that is uniform in each subgroup but
  mentions another name (a value read from memory at `gl_SubgroupID`, for
  example) is erased and can raise a false alarm.
- GLSL subgroup route: a collective's value never counts, so an index
  computed from a shuffle raises a false alarm even when it permutes the
  lanes of a full subgroup (Vulkan does not promise full subgroups). A
  local that a loop changes is unknown in the loop, unless the loop's
  continuing step adds an amount the loop does not change, and unknown
  after it. A collective in an operand of `?:`, `&&`, or `||` counts as
  reached wherever the whole expression is, since the front end evaluates
  both operands; its partial participation can go unreported (its value is
  still unknown, so no race is hidden). A loop with a `break` or `return`
  under control not uniform in the subgroup makes every site in it
  `partial_participation`. A switch, an image store statement, and an
  invocation terminated in a helper are rejected with exit code 2.
- A helper's value is exact when its returns sit in branches; after a
  return in a loop it is unknown. A variable that a branch assigns is
  unknown after the branch when its value there passes 512 expression
  nodes (a hash's mixing steps). A variable that a loop changes is
  unknown in each iteration and after the loop, unless the loop has a
  known range and steps it on every iteration by an amount the loop does
  not change (`+=`, `-=`, or `*=`, `/=`, `<<=`, `>>=` by a literal). Such a
  variable is unknown after a `break`. When the loop or the step multiplies
  or divides, its values are listed for 64 iterations at most (fewer for a
  large factor) and unknown past them, except that a division or right
  shift reaches its limit by step 32. A loop of at most 16 literal
  iterations that carries another variable (an increment under a
  condition) is unrolled. Increments under a guard `e < x`, with `x`
  unsigned and only divided or shifted right, are exact where the guard
  holds when the loop uses them only under it. Both can raise false
  alarms.
- The protocol that every subgroup-route pass needs orders a `__syncwarp`
  only when the call has no mask, a literal mask (a macro expands to one),
  or a `const` variable that a full-mask literal initializes. With a full
  mask in another form, a kernel that relies on that `__syncwarp` raises a
  false alarm. The protocol gives a warp operation's result an unknown
  value, so a kernel whose safety depends on such a value raises one too.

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
