# The protocol as JSON (`--export-protocol`)

`faial-drf --export-protocol FILE` writes the MAP kernel of every kernel the
run analyses to `FILE`. With `-` it goes to the standard output, ahead of
whatever else the run prints there. The MAP kernel is the
protocol with the launch shape and the user's assumptions applied, before
anything is rewritten for the solver: the same kernel `--show-map` prints, with
the same access ids. `App.map_stage` builds it for both, so what a tool reads
from the export is what the analysis goes on to check.

The file is written before the analysis starts and the analysis then runs as
usual, so one run gives the protocol and the verdict. Add `--stop-at=map` to
skip the analysis of an ordinary kernel; a subgroup kernel then stops with an
error (exit 123) after the file is written.

```
faial-drf --block-dim 128 --export-protocol k.json kernel.cu                 # verdict + k.json
faial-drf --block-dim 128 --export-protocol k.json --stop-at=map kernel.cu   # k.json and the printed protocol
```

The printed form is for a person: an unsigned operator is a `u` suffix, a
conversion is a C cast, a loop is set-builder notation. Reading that back means
guessing precedence, widths and which words are variables. In the export every
node says what it is, every operator that has a signedness carries it, every
conversion carries its scalar type, and every variable its kind.

## Top level

```json
{ "format": "faial-protocol", "version": 1, "kernels": [ KERNEL, ... ] }
```

`version` goes up whenever a consumer written against the previous shape could
misread the output. Adding a field does not count, so a consumer should ignore
fields it does not know and refuse a `version` it does not know.

There is one `KERNEL` per kernel and per level the run checks (`--all-levels`
gives two per kernel).

## Kernel

| Field | Meaning |
|---|---|
| `name` | the kernel's name |
| `level` | `"block"` or `"grid"`: the level the kernel was prepared for. At grid level only the arrays every block shares remain, and barriers are gone |
| `subgroup` | `true` when the run routes the kernel to the subgroup analysis. The export is then the protocol its memory check falls back on, without its warp barriers, so every `sync` is a block barrier; collectives, participation, and warp barriers are not part of a protocol and are not here |
| `visibility` | `"__global__"` or `"__device__"` |
| `block_dim`, `grid_dim` | `[x, y, z]` when the run fixed them, else `null` |
| `arrays` | list of `ARRAY` |
| `globals` | list of `PARAM`: variables with one value for all threads |
| `locals` | list of `PARAM`: variables with a value per thread (`threadIdx.*` and thread-local parameters) |
| `pre` | `BEXP`: the precondition every thread may assume in every phase |
| `code` | list of `STMT` |

`ARRAY` is `{ "name", "hierarchy": "global" | "shared" | "constant",
"element_type": "<C spelling, may be empty>", "element_width": <bytes or null>,
"size": [<extent or null>, ...] }`. An index of an access counts elements of
this array, whatever the type of the pointer the source went through: an access
through a pointer of another type has already been rewritten into the cells it
covers.

`PARAM` is `{ "var": VAR, "type": TYPE, "bound": BEXP }`. `bound` is what the
analysis assumes about the variable on account of its type (or of an
assumption that replaced it); it is what `Params.to_bexp` conjoins.

`VAR` is `{ "name", "var_kind" }`, plus `"label"` and `"location"` where the
variable is introduced (a `PARAM`, a loop, a `decl`), each only when the
variable has one: the key is left out, not `null`. `var_kind` is one of
`kernel-parameter`, `gpu-runtime`, `loop-variable`, `decl`, `synthesized`,
`launch-parameter`, `read-result`, `function-result`, `atomic-result`, `array`.

`TYPE` is `{ "spelling", "scalar": SCALAR | null, "width": <bytes or null> }`.
`SCALAR` is `{ "name", "kind": "sint" | "uint" | "float" | "bool", "bytes" }`.

`LOCATION` is `{ "filename", "line", "col_start", "col_finish" }`, 1-based,
with `col_finish` one past the last column, or `null` when the filename is
empty (for example, a node the front end synthesised).

## Statements

A body is always a list; `skip` is the empty list and a sequence is the list
itself.

| `kind` | Fields |
|---|---|
| `access` | `id` (integer, or `null` before ids are assigned), `array` (name), `index` (list of `NEXP`, one per dimension), `mode`, `location`. `mode` is `"read"`, or `"write"` with `payload` (the literal stored, or `null`; two stores of one literal are taken not to conflict), or `"atomic"` with `atomic: { "name", "operation" }`: `name` is the CUDA name with its scope suffix (`atomicAdd_block`), and `operation` is `{ "name", "operands" }`, with one operand (two for CAS: expected, then new), `null` where the front end could not lower it |
| `sync` | `mode` (`arrive`, `wait`, `arrive_and_wait`, `arrive_and_drop`), `id` (`NEXP`: the barrier slot), `participants` (`NEXP` or `null`), `syncthreads` (`true` for an `arrive_and_wait` on slot 0 with no participants: `__syncthreads()`, and also PTX `bar.sync 0`), `location` |
| `if` | `cond` (`BEXP`), `then`, `else` (bodies) |
| `loop` | `var` (`VAR`), `type` (`SCALAR`), `direction` (`increase`, `decrease`), `lower`, `upper` (`NEXP`, both inclusive), `step` (`{ "op": "add" | "mul", "by": NEXP }`), `cond` (`BEXP`: an extra predicate on the variable), `where` (`BEXP`), `body` |
| `decl` | `var` (`VAR`), `type` (`TYPE`), `cond` (`BEXP`: what is assumed of the variable), `body`. A variable nothing else constrains, such as the value of an expression the front end could not read |

`where` of a loop is everything the loop says about its variable, as the
analysis assumes it: the bounds, the stride, the type's range and `cond`
(`Cond_range.to_bexp`). A consumer that wants the set of values the variable
takes should use `where` rather than rebuild it from `lower`, `upper` and
`step`, because that is the formula the verdict rests on.

## Expressions

`NEXP` (a number):

| `kind` | Fields |
|---|---|
| `var` | `var` (`VAR`) |
| `num` | `value` |
| `binary` | `op`, `lhs`, `rhs`, and `signed` (boolean) for `add`, `sub`, `mul`, `div`, `mod`, `shr`. The other operators are `shl`, `bit_and`, `bit_or`, `bit_xor` |
| `unary` | `op` (`neg`, `bit_not`), `arg` |
| `convert` | `type` (`SCALAR`), `arg`: a C conversion to that type |
| `read` | `array`, `version`, `type` (`SCALAR` or `null`), `address` (boolean), `args`: the value a load yields. Two `read` nodes with the same array, version and arguments are the same value. The printed form is `$read_ARRAY(version, args)` |
| `call` | `name`, `args`: a function the analysis does not interpret |
| `if` | `cond` (`BEXP`), `then`, `else` |
| `cast_int` | `arg` (`BEXP`): 1 if it holds, else 0 |

`BEXP` (a condition):

| `kind` | Fields |
|---|---|
| `bool` | `value` |
| `rel` | `op` (`eq`, `ne`, `lt`, `le`, `gt`, `ge`), `lhs`, `rhs` (`NEXP`), and `signed` for the four orderings |
| `and`, `or` | `lhs`, `rhs` (`BEXP`) |
| `not` | `arg` (`BEXP`) |
| `cast_bool` | `arg` (`NEXP`): it is not zero |
| `thread_unif` | `arg` (`NEXP`): the two threads the analysis compares agree on it |
| `pred` | `name`, `args` (`NEXP`): a named predicate |
| `distinct` | `args` (`NEXP`): pairwise different |
| `atomic_result` | `target` (`VAR`), `array`, `index`, `operation` |

An operator carries its signedness and not its width. The width of an unsigned
operation is that of its operands, which a `convert` node, a variable's type or
a `read`'s type gives.

## What the export does not say

It is the protocol, so it has the accesses and the conditions under which they
happen; of the values stored, only a write's literal `payload`. It is as good as the inference that built
it: an expression the front end could not read is a `decl` of an unconstrained
variable, and a pointer view whose step is not known reaches the array at an
unconstrained index.
