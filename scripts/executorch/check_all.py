"""Run faial-drf on every expanded ExecuTorch shader variant.

Usage: python3 check_all.py GLSL_DIR RESULT_DIR [--faial EXE] [--jobs N]
                            [--timeout SECONDS] [--match REGEX] [-- FAIAL_ARGS...]

GLSL_DIR is the output of expand_shaders.py; glsl-to-json must be on PATH.
For each variant RESULT_DIR gets <variant>.out (the faial-drf report), and
RESULT_DIR/results.tsv one line: variant, verdict, seconds, first racy line.
Verdicts: drf (exit 0), alarm (exit 1), rejected (exit 2), timeout, error.
"""

import argparse
import concurrent.futures
import os
import re
import subprocess
import time

ANSI = re.compile(r"\x1b\[[0-9;]*m")
VERDICT = {0: "drf", 1: "alarm", 2: "rejected"}


def check(args, glsl_dir, result_dir, name):
    cmd = [args.faial, "-I", glsl_dir, *args.faial_args, os.path.join(glsl_dir, name + ".glsl")]
    start = time.time()
    try:
        p = subprocess.run(cmd, capture_output=True, text=True, timeout=args.timeout)
        verdict = VERDICT.get(p.returncode, "error")
        out = p.stdout + p.stderr
    except subprocess.TimeoutExpired:
        verdict, out = "timeout", ""
    seconds = time.time() - start
    with open(os.path.join(result_dir, name + ".out"), "w") as f:
        f.write(out)
    line = ""
    if verdict == "alarm":
        m = re.search(r"^\s*(\d+ \|.*)$", ANSI.sub("", out), re.M)
        line = m.group(1).strip() if m else ""
    return name, verdict, seconds, line


def main():
    root = os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
    ap = argparse.ArgumentParser(usage=__doc__)
    ap.add_argument("glsl_dir")
    ap.add_argument("result_dir")
    ap.add_argument("--faial", default=os.path.join(root, "_build", "default", "drf", "bin", "main.exe"))
    ap.add_argument("--jobs", type=int, default=4)
    ap.add_argument("--timeout", type=float, default=120)
    ap.add_argument("--match", default="")
    ap.add_argument("faial_args", nargs="*")
    args = ap.parse_args()
    glsl_dir, result_dir = os.path.abspath(args.glsl_dir), os.path.abspath(args.result_dir)
    os.makedirs(result_dir, exist_ok=True)
    names = sorted(
        f[: -len(".glsl")]
        for f in os.listdir(glsl_dir)
        if f.endswith(".glsl") and re.search(args.match, f)
    )
    counts = {}
    rows = []
    with concurrent.futures.ThreadPoolExecutor(args.jobs) as pool:
        for i, row in enumerate(pool.map(lambda n: check(args, glsl_dir, result_dir, n), names), 1):
            rows.append(row)
            counts[row[1]] = counts.get(row[1], 0) + 1
            print(f"\r{i}/{len(names)} {counts}", end="", flush=True)
    print()
    with open(os.path.join(result_dir, "results.tsv"), "w") as f:
        for name, verdict, seconds, line in rows:
            f.write(f"{name}\t{verdict}\t{seconds:.1f}\t{line}\n")
    print(f"{len(rows)} variants: " + ", ".join(f"{k} {v}" for k, v in sorted(counts.items())))


if __name__ == "__main__":
    main()
