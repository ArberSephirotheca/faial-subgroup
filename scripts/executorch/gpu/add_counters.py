"""Copy an expanded reduce2d variant and count its two racy writes.

Usage: python3 add_counters.py IN.glsl OUT.glsl

The copy adds a storage buffer at binding 4 and one atomicAdd before each of
the two writes that faial-drf reports: cnt[wg * 16 + smi] for shared_vecs[smi]
(wg = gl_WorkGroupID.z % 4) and cnt[64 + z] for the output texel at depth z.
Nothing else changes.
"""

import sys


def main():
    if len(sys.argv) != 3:
        sys.exit(__doc__)
    s = open(sys.argv[1]).read()
    edits = [
        (
            "shared vec4 shared_vecs[MAX_NTHREADS];\n",
            "shared vec4 shared_vecs[MAX_NTHREADS];\n"
            "// INSTRUMENTATION: write counters (cnt[0..63]: shared slot per workgroup; cnt[64..]: output texel z)\n"
            "layout(set = 0, binding = 4) buffer CntBuffer { uint cnt[]; };\n",
        ),
        (
            "  shared_vecs[smi] = accum;\n",
            "  atomicAdd(cnt[(gl_WorkGroupID.z % 4u) * 16u + uint(smi)], 1u);  // INSTRUMENTATION\n"
            "  shared_vecs[smi] = accum;\n",
        ),
        (
            "    write_texel(tout, scan_pos, POSTPROCESS(accum));\n",
            "    atomicAdd(cnt[64u + uint(scan_pos.z)], 1u);  // INSTRUMENTATION\n"
            "    write_texel(tout, scan_pos, POSTPROCESS(accum));\n",
        ),
    ]
    for old, new in edits:
        if s.count(old) != 1:
            sys.exit(f"expected one occurrence of: {old.strip()}")
        s = s.replace(old, new)
    open(sys.argv[2], "w").write(s)


if __name__ == "__main__":
    main()
