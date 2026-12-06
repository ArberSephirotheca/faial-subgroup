# Checking ExecuTorch's Vulkan shaders

This guide reproduces two bugs that `faial-drf` found in the Vulkan backend of
ExecuTorch, and shows how to check all of its compute shaders. After the build,
each bug check takes seconds and the check of all shaders about 20 minutes on
4 cores; the optional GPU part needs a Linux machine with a Vulkan driver.

| Bug | Code | Effect | Trees |
|---|---|---|---|
| 1. reduce2d gets the wrong workgroup size | `reduce_gwg` in `$ET/backends/vulkan/runtime/graph/ops/impl/Reduce.cpp` | 4 threads write each output texel and shared slot (a data race with equal values) and the kernel runs 2-4x slower | sarc-acl/executorch branch sarc/1.5; fixed in pytorch/executorch by 3faa2e4d07 (#22348) |
| 2. 4-bit linear writes into the next row | `linear_qcsnw_tiled.glsl` with `linear_qcs4w` | for N % 8 == 4 and buffer output, columns 0-3 of most rows are wrong and one texel past the tensor is written | sarc-acl/executorch branch sarc/1.5; pytorch/executorch `main` (e47f9ac3a2) |

## 1. Build faial-subgroup and glsl-to-json

Follow "Build from source" and the GLSL paragraph of [the README](../README.md):

```bash
git clone --recurse-submodules https://github.com/ArberSephirotheca/faial-subgroup.git
cd faial-subgroup && export FAIAL="$PWD"
./configure.sh && make faial-drf
cmake -S glsl-to-json -B glsl-to-json/build -DCMAKE_BUILD_TYPE=Release
cmake --build glsl-to-json/build
export PATH="$FAIAL/glsl-to-json/build:$PATH"
```

`make faial-drf` leaves the checker at `$FAIAL/faial-drf`. The CUDA translator
is not needed.

## 2. Get ExecuTorch and expand its shaders

ExecuTorch keeps its shaders as templates (`.glsl` plus `.yaml`) that its own
generator expands into about 1,200 variants. Only `$ET/backends/vulkan/runtime`
is needed:

```bash
git clone --filter=blob:none --no-checkout https://github.com/sarc-acl/executorch.git et
cd et && export ET="$PWD"
git sparse-checkout set backends/vulkan/runtime
git checkout e4c274cd603c23160cc5313ca3a2fe787f90e952    # sarc/1.5: both bugs
cd ..
python3 -m venv venv && venv/bin/pip install pyyaml==6.0.4
venv/bin/python $FAIAL/scripts/executorch/expand_shaders.py "$ET" glsl
export OUT="$PWD/glsl"
```

`scripts/executorch/expand_shaders.py` runs ExecuTorch's generator without a
GLSL compiler. `$OUT` then holds one `.glsl` file per variant, the headers they
include, and `variants.tsv` (variant, template). For bug 2 on upstream, clone
https://github.com/pytorch/executorch.git and check out
e47f9ac3a24a87e758b176566534cc59ebcaf68d instead; the steps were run on the
sarc/1.5 tree, and on `main` the 4-bit shader body and host check are the same
as there.

## 3. Reproduce bug 1 (reduce2d)

Most ExecuTorch shaders take their workgroup size from specialization
constants, so the size the host picks must be given with `--block-dim`, and
the shader's own specialization constants with `--assume`. For `sum2d` over
dims [-2, -1] of a channels-packed NCHW tensor, the host code sets the
constants `packed_dim = 2` (C), `reduce_dim1 = 1` (H), `reduce_dim2 = 0` (W),
`group_dim = 2` (`add_reduce2d_node`), and `reduce_gwg` asks for 4 threads on
both reduced axes, {4,4,1}, because it reads the group axis from
`resize_args[2]`, which is `reduce_dim2` for reduce2d:

```bash
A='packed_dim == 2 && reduce_dim1 == 1 && reduce_dim2 == 0 && group_dim == 2'
$FAIAL/faial-drf -I $OUT --block-dim='[4,4,1]' --assume "$A" $OUT/sum2d_float.glsl
```

```
Kernel 'main' has 2 data-races.
...
117 |     write_texel(tout, scan_pos, POSTPROCESS(accum));
...
89 |   shared_vecs[smi] = accum;
```

The shader's thread id is `(local[reduce_dim1], local[group_dim])`, so the 4
threads that differ on `reduce_dim2` share it. With the size the shader
expects, 4 on `reduce_dim1` and 4 on `group_dim`, it is DRF:

```bash
$FAIAL/faial-drf -I $OUT --block-dim='[1,4,4]' --assume "$A" $OUT/sum2d_float.glsl
```

```
Kernel 'main' is DRF!
```

## 4. Reproduce bug 2 (4-bit linear)

`QuantizedLinearQCSNW.cpp` dispatches `linear_qcs4w_tiled_*` with workgroup
{64,1,1} and passes the sizes of the output {N, M}, the input {K, M}, and the
prepacked weight {N/2, K} as push constants. The host only checks N % 4 == 0
and K % 4 == 0 (`can_use_tiled_impl`). Give those facts, and compare N % 8:

```bash
V=$OUT/linear_qcs4w_tiled_buffer_buffer_buffer_texture2d_float_o4x1.glsl
H='out_sizes.x % 4 == 0 && in_sizes.x % 4 == 0 && in_sizes.y == out_sizes.y && weight_sizes.x * 2 == out_sizes.x && weight_sizes.y == in_sizes.x'
$FAIAL/faial-drf -I $OUT --block-dim='[64,1,1]' --assume "$H && out_sizes.x % 8 == 0" $V
$FAIAL/faial-drf -I $OUT --block-dim='[64,1,1]' --assume "$H && out_sizes.x % 8 == 4" $V
```

```
Kernel 'main' is DRF!
Kernel 'main' has 1 data-race.
...
161 |       t_out[out_bufi + 0] = scaled_sums;
170 |       t_out[out_bufi + 1] = scaled_sums;
```

The witness (the tables under the race) shows two threads and an N, for
example N = 92. Each thread writes two texels of a row of N/4 texels, and only
the row is bounds-checked; when N/4 is odd, the last thread of a row writes the
first texel of the next row.

## 5. Check every shader

```bash
python3 $FAIAL/scripts/executorch/check_all.py $OUT results --faial $FAIAL/faial-drf --jobs 4 -- --timeout 10000
```

`scripts/executorch/check_all.py` writes each report to `results/<variant>.out`
and a summary to `results.tsv` in the same folder (variant, verdict, seconds,
first racy line). `--match REGEX` selects variants, and options after `--` go
to every `faial-drf` run (here a 10 s solver limit). On sarc/1.5 it takes about
20 minutes on 4 cores and gives 816 DRF and 381 alarms.

An alarm is not yet a bug: without `--block-dim` a shader whose size comes
from specialization constants runs with 1,024 threads, and every uniform
(tensor sizes, strides, limits) is unconstrained. To triage an alarm, find the
dispatch in `$ET/backends/vulkan/runtime/graph/ops/impl` and rerun with:

- `--block-dim` set to the local size the host picks (the default picker in
  `ComputeGraph::create_lwg` gives one of 35 sizes, a power of two per axis,
  at most 64 threads);
- `--assume` for the specialization constants (`reduce_dim == 1`) and for the
  host's facts about the uniforms, by the names in the `--show-map` output
  (`out_sizes.x`, `outp.strides[0].x`).

For the 343 alarms of sarc/1.5 outside the cooperative-matrix shaders, this
left: 108 DRF at the real local size, 2 DRF at the one size checked of their
possible sizes, 16 DRF with the specialization constants tied to the local
size, 42 DRF with sizes, strides, and limits in [1, 65535], 13 DRF with a host
check, 12 in shaders the host never dispatches, 93 whose witness needs an
unknown value (checker imprecision), 30 that reach the 10 s solver limit with
no witness, 11 that need relations between tensor sizes, and the two bugs
above (8 variants each).
`documentation/trust-base.md` lists what the checker assumes about GLSL.

## 6. Confirm on a GPU (optional)

`scripts/executorch/gpu/etrepro.cpp` dispatches the expanded variants with the
parameters that ExecuTorch's host code computes, without ExecuTorch's runtime
and without robustness features (ExecuTorch enables none). It needs the Vulkan
loader and headers, a C++17 compiler, and `glslc` (Vulkan SDK or shaderc) on
the machine that compiles the shaders. ExecuTorch compiles with the flags
below.

```bash
g() { glslc -fshader-stage=compute --target-env=vulkan1.1 -Werror -O -I "$OUT" "$@"; }
g $OUT/linear_qcs4w_tiled_buffer_buffer_buffer_texture2d_float_o4x1.glsl -o qcs4w.spv
g $OUT/sum2d_float.glsl -o sum2d.spv
python3 $FAIAL/scripts/executorch/gpu/add_counters.py $OUT/sum2d_float.glsl sum2d_counted.glsl
g sum2d_counted.glsl -o sum2d_counted.spv
g++ -std=c++17 -O2 -o etrepro $FAIAL/scripts/executorch/gpu/etrepro.cpp -lvulkan
```

Bug 2: every 4-bit weight is 9 (1 after the -8 offset) and every scale 1, so
the correct value of row m is K(m+1) whatever the weight packing; a guard area
after the output catches the write past the end. Run the control first:

```bash
./etrepro qcs4w qcs4w.spv 128 61 64 200   # N, M, K, runs
./etrepro qcs4w qcs4w.spv 124 61 64 200
```

On an NVIDIA Thor (Vulkan 1.4, driver 595.78) the control was correct in all
runs, and N = 124 gave:

```
  first texel of a row (rows 1..60) wrong: 60 of 60 rows at least once; 11989 of 12000 row-runs
  write past the end of the tensor: 200 of 200 runs
  e.g. row 1 texel 0: got 0, expected 128
```

A few runs were correct (a race, not a fixed index error). The wrong value
comes from the thread of the row above, whose out-of-range scale read gave 0
on this driver.

Bug 1: `scripts/executorch/gpu/add_counters.py` adds only atomic counters at
the two racy writes. Arguments: counters (0/1), local size, C, H, W, runs.

```bash
./etrepro reduce2d sum2d_counted.spv 1 4 4 1 16 5 6 100   # ExecuTorch's size
./etrepro reduce2d sum2d_counted.spv 1 1 4 4 16 5 6 100   # the intended size
./etrepro reduce2d sum2d.spv 0 4 4 1 4096 64 64 50
./etrepro reduce2d sum2d.spv 0 1 4 4 4096 64 64 50
```

Both sizes give correct sums. With {4,4,1} each output texel and each used
shared slot is written 4 times per dispatch, against once with {1,4,4}; on the
Thor 50 dispatches took 27-51 ms against 13.5-13.8 ms.

The harness uses the first Vulkan device and does not request
`VK_KHR_portability_enumeration`, so it does not run on MoltenVK as written.
