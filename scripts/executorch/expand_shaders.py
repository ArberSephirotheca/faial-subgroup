"""Expand ExecuTorch's Vulkan GLSL templates into one file per shader variant.

Usage: python3 expand_shaders.py EXECUTORCH_ROOT OUT_DIR

It runs ExecuTorch's own generator (backends/vulkan/runtime/gen_vulkan_spv.py)
without a GLSL compiler, so OUT_DIR gets the GLSL source of every variant and
the headers they include, and variants.tsv maps each variant to its template.
The generator needs PyYAML.
"""

import os
import sys
import tempfile


def main() -> None:
    if len(sys.argv) != 3:
        sys.exit(__doc__)
    root, out = (os.path.abspath(a) for a in sys.argv[1:])
    runtime = os.path.join(root, "backends", "vulkan", "runtime")
    sys.path.insert(0, runtime)
    import gen_vulkan_spv as g  # noqa: E402

    env = dict(g.DEFAULT_ENV)
    env.update(g.TYPE_MAPPINGS)
    env.update(g.UTILITY_FNS)
    glsl = os.path.join(runtime, "graph", "ops", "glsl")
    gen = g.SPVGenerator([glsl], env, None)
    os.makedirs(out, exist_ok=True)
    with tempfile.TemporaryDirectory() as cache:
        gen.generateSPV(out, cache_dir=cache, force_rebuild=True)
    with open(os.path.join(out, "variants.tsv"), "w") as f:
        for name, (src, _params) in sorted(gen.output_file_map.items()):
            f.write(f"{name}\t{os.path.relpath(src, root)}\n")
    print(f"{len(gen.output_file_map)} variants in {out}")


if __name__ == "__main__":
    main()
