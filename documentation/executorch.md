# Checking ExecuTorch's Vulkan shaders

This guide reproduces two bugs that `faial-drf` found in the Vulkan backend of
ExecuTorch, and shows how to check its other compute shaders.

| Bug | Code | Effect | Trees |
|---|---|---|---|
| 1. reduce2d gets the wrong workgroup size | `reduce_gwg` in `$ET/backends/vulkan/runtime/graph/ops/impl/Reduce.cpp` | 4 threads write each output texel and shared slot (equal values) and the kernel runs 2-4x slower | sarc-acl/executorch branch sarc/1.5; fixed in pytorch/executorch by 3faa2e4d07 (#22348) |
| 2. 4-bit linear writes into the next row | `linear_qcsnw_tiled.glsl` with `linear_qcs4w` | for N % 8 == 4 and buffer output, columns 0-3 of most rows are wrong and one texel past the tensor is written | sarc-acl/executorch branch sarc/1.5; pytorch/executorch `main` (e47f9ac3a2) |

## 1. Build faial-subgroup and glsl-to-json

See "Build from source" and the GLSL paragraph of [the README](../README.md):

```bash
git clone --recurse-submodules https://github.com/ArberSephirotheca/faial-subgroup.git
cd faial-subgroup && export FAIAL="$PWD"
./configure.sh && make faial-drf
cmake -S glsl-to-json -B glsl-to-json/build -DCMAKE_BUILD_TYPE=Release
cmake --build glsl-to-json/build
export PATH="$FAIAL/glsl-to-json/build:$PATH"
```

## 2. Get ExecuTorch and expand its shaders

ExecuTorch keeps its shaders as templates that its own generator expands into
variants. `scripts/executorch/expand_shaders.py` runs that generator without a
GLSL compiler:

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

For bug 2 on upstream, clone https://github.com/pytorch/executorch.git at
e47f9ac3a24a87e758b176566534cc59ebcaf68d instead. The steps below were run on
the sarc/1.5 tree; on `main` the 4-bit shader and its host check are the same.

## 3. Bug 1 (reduce2d)

A shader whose workgroup size comes from specialization constants needs the
size the host picks (`--block-dim`) and the shader's constants (`--assume`).
For `sum2d` over the H and W dims of a channels-packed tensor,
`add_reduce2d_node` sets `packed_dim = 2`, `reduce_dim1 = 1`,
`reduce_dim2 = 0`, `group_dim = 2`, and `reduce_gwg` picks {4,4,1}: it reads
the group axis from `resize_args[2]`, which is `reduce_dim2` for reduce2d.

```bash
A='packed_dim == 2 && reduce_dim1 == 1 && reduce_dim2 == 0 && group_dim == 2'
$FAIAL/faial-drf -I $OUT --block-dim='[4,4,1]' --assume "$A" $OUT/sum2d_float.glsl
$FAIAL/faial-drf -I $OUT --block-dim='[1,4,4]' --assume "$A" $OUT/sum2d_float.glsl
```

The first run reports 2 data races (the output texel and `shared_vecs[smi]`):
the shader's thread id `(local[reduce_dim1], local[group_dim])` is the same
for the 4 threads that differ on `reduce_dim2`. The second run, with the size
the shader expects, is DRF.

## 4. Bug 2 (4-bit linear)

`QuantizedLinearQCSNW.cpp` dispatches `linear_qcs4w_tiled_*` with workgroup
{64,1,1} and passes the sizes of the output {N, M}, the input {K, M}, and the
prepacked weight {N/2, K} as push constants. The host only checks N % 4 == 0
and K % 4 == 0 (`can_use_tiled_impl`):

```bash
V=$OUT/linear_qcs4w_tiled_buffer_buffer_buffer_texture2d_float_o4x1.glsl
H='out_sizes.x % 4 == 0 && in_sizes.x % 4 == 0 && in_sizes.y == out_sizes.y && weight_sizes.x * 2 == out_sizes.x && weight_sizes.y == in_sizes.x'
$FAIAL/faial-drf -I $OUT --block-dim='[64,1,1]' --assume "$H && out_sizes.x % 8 == 0" $V
$FAIAL/faial-drf -I $OUT --block-dim='[64,1,1]' --assume "$H && out_sizes.x % 8 == 4" $V
```

The first run is DRF; the second reports a data race between the two stores
`t_out[out_bufi + 0]` and `t_out[out_bufi + 1]`. Each thread writes two texels
of a row of N/4 texels and only the row is bounds-checked, so when N/4 is odd
the last thread of a row writes the first texel of the next row.

## 5. Check other shaders

```bash
python3 $FAIAL/scripts/executorch/check_all.py $OUT results --faial $FAIAL/faial-drf --jobs 4 -- --timeout 10000
```

`scripts/executorch/check_all.py` writes each report to `results/<variant>.out`
and one line per variant to `results.tsv` (verdict, seconds, first racy line).
`--match REGEX` selects variants; options after `--` go to every run.

Without `--block-dim`, a shader whose size comes from specialization constants
is checked with 1,024 x 1 x 1 threads and with unconstrained uniforms (tensor
sizes, strides, limits). So a DRF verdict holds for that launch only, and an
alarm is not yet a bug. Give the host's facts from the dispatch code in
`$ET/backends/vulkan/runtime/graph/ops/impl`: `--block-dim` for the local size
(the default picker `ComputeGraph::create_lwg` gives a power of two per axis,
at most 64 threads), and `--assume` for the specialization constants and the
uniforms, by the names that `--show-map` prints (`out_sizes.x`,
`outp.strides[0].x`). `documentation/trust-base.md` lists what the checker
assumes about GLSL.

## 6. Confirm on a GPU (optional)

`scripts/executorch/gpu/etrepro.cpp` dispatches the expanded variants with the
parameters that ExecuTorch's host code computes, with no robustness features
(ExecuTorch enables none). It needs a Linux machine with a Vulkan driver, the
Vulkan headers, and a C++17 compiler; `glslc` compiles the shaders with
ExecuTorch's flags:

```bash
g() { glslc -fshader-stage=compute --target-env=vulkan1.1 -Werror -O -I "$OUT" "$@"; }
g $OUT/linear_qcs4w_tiled_buffer_buffer_buffer_texture2d_float_o4x1.glsl -o qcs4w.spv
python3 $FAIAL/scripts/executorch/gpu/add_counters.py $OUT/sum2d_float.glsl sum2d_counted.glsl
g sum2d_counted.glsl -o sum2d_counted.spv
g++ -std=c++17 -O2 -o etrepro $FAIAL/scripts/executorch/gpu/etrepro.cpp -lvulkan

./etrepro qcs4w qcs4w.spv 128 61 64 200   # N, M, K, runs: the control
./etrepro qcs4w qcs4w.spv 124 61 64 200
./etrepro reduce2d sum2d_counted.spv 1 4 4 1 16 5 6 100   # ExecuTorch's size
./etrepro reduce2d sum2d_counted.spv 1 1 4 4 16 5 6 100   # the intended size
```

For bug 2 the harness sets every 4-bit weight to 9 (1 after the -8 offset)
and every scale to 1, so the correct value of row m is K(m+1), and a guard area
after the output catches the write past the end. On
an NVIDIA Thor the control was correct, and with N = 124 the first texel of
rows 1-60 was wrong in almost every run and the write past the end occurred in
every run. For bug 1, `add_counters.py` adds only atomic counters at the two
racy writes: with {4,4,1} each output texel is written 4 times per dispatch,
against once with {1,4,4}; the sums are correct in both. The harness uses the
first Vulkan device and does not run on MoltenVK as written.
