"""Repository lints that CI runs; each replaces a rule that used to be prose.

Usage:
  python3 scripts/lint_repo.py static
  python3 scripts/lint_repo.py commits RANGE
  python3 scripts/lint_repo.py test-count LOG

static      environment reads, the size of AGENTS.md, and the paths that the docs cite.
commits     first-parent, non-merge commit titles in RANGE use "area: summary",
            and no commit in RANGE edits a dated record.
test-count  the "N tests run" lines in LOG add up to at least .github/test-count.
"""
import os
import re
import subprocess
import sys

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))

# An evaluation run reads its options from the command line, not from the
# environment.  These are the reads that exist; a new one fails the lint.
ENV_READS = {
    "drf/genie/co_reach.ml",
    "drf/lib/delinearize.ml",
    "inference/bin/c_ast.ml",
    "stage0/lib/parallel.ml",
    "stage0/lib/phase_timer.ml",
    "stage0/lib/stats.ml",
}

# Docs whose cited paths must exist.
DOCS = [
    "AGENTS.md",
    "README.md",
    "documentation/trust-base.md",
    "documentation/subgroup-map-formalization.md",
    "documentation/protocol-json.md",
    "documentation/executorch.md",
]

# The 2026-12-05 ablation (documentation/records/2026-12-05-agent-text-ablation)
# found that agent instructions beyond the build pointer did not help and,
# under friction, hurt.  Grow a check, not AGENTS.md.
AGENTS_MAX_BYTES = 400

# Records of one point in time: they are not edited to follow the code.
DATED_PREFIX = "documentation/records/"
DATED = {
    "documentation/upstream-parity-recovery.md",
    "documentation/upstream-port-verification.md",
    "documentation/upstream-port-verification.json",
    "documentation/ggml-cuda-alarm-investigation.md",
}

TITLE = re.compile(r"^[a-z0-9][a-z0-9_./-]*(, [a-z0-9][a-z0-9_./-]*)*: \S")
PATHLIKE = re.compile(r"^[A-Za-z0-9_.-]+(/[A-Za-z0-9_.-]+)+/?$|^[A-Za-z0-9_-]+\.(ml|mli|md|cu|json|yml|sh|py)$")


def git(*args):
    return subprocess.run(["git", *args], cwd=ROOT, capture_output=True, text=True, check=True).stdout


def check_env_reads():
    errors = []
    out = git("grep", "-lE", r"Sys\.getenv(_opt)?", "--", "*.ml",
              ":!*/test/*", ":!examples/*", ":!third_party/*")
    for path in out.split():
        if path not in ENV_READS:
            errors.append(f"{path}: reads the environment; take the value as a CLI option instead")
    return errors


def cited_paths(text):
    for m in re.finditer(r"`([^`\n]+)`", text):
        yield m.group(1).strip()
    for m in re.finditer(r"\]\(([^)\s#]+)(#[^)]*)?\)", text):
        yield m.group(1).strip()


def check_agents_size():
    size = os.path.getsize(os.path.join(ROOT, "AGENTS.md"))
    if size > AGENTS_MAX_BYTES:
        return [f"AGENTS.md is {size} bytes (limit {AGENTS_MAX_BYTES}); "
                "turn the new rule into a test or lint instead"]
    return []


def check_doc_paths():
    errors = []
    tracked = set(git("ls-files").split())
    basenames = {os.path.basename(p) for p in tracked}
    dirs = {os.path.dirname(p) for p in tracked}
    for doc in DOCS:
        text = open(os.path.join(ROOT, doc)).read()
        here = os.path.dirname(doc)
        for token in cited_paths(text):
            if "://" in token or token.startswith(("-", "$", "~")) or "<" in token:
                continue
            if token.startswith(("/Users/", "/home/")):
                errors.append(f"{doc}: cites the personal path {token}")
                continue
            if token.startswith("/"):
                continue
            if not PATHLIKE.match(token):
                continue
            candidates = [os.path.normpath(os.path.join(here, token)), os.path.normpath(token)]
            if any(c.rstrip("/") in tracked or c.rstrip("/") in dirs or
                   os.path.exists(os.path.join(ROOT, c)) for c in candidates):
                continue
            if "/" not in token and token in basenames:
                continue
            errors.append(f"{doc}: cites {token}, which does not exist")
    return errors


def check_commits(rng):
    errors = []
    for line in git("log", "--first-parent", "--no-merges", "--format=%h %s", rng).splitlines():
        sha, _, subject = line.partition(" ")
        if not TITLE.match(subject):
            errors.append(f"{sha}: title {subject!r} is not 'area: summary'")
    sha = None
    for line in git("log", "--first-parent", "--no-merges", "--format=@%h", "--name-status", rng).splitlines():
        if line.startswith("@"):
            sha = line[1:]
            continue
        fields = line.split("\t")
        if len(fields) < 2 or fields[0].startswith("A"):
            continue
        path = fields[-1]
        if path in DATED or path.startswith(DATED_PREFIX):
            errors.append(f"{sha}: edits the dated record {path}")
    return errors


def check_test_count(log):
    expected = int(open(os.path.join(ROOT, ".github/test-count")).read().split()[0])
    total = sum(int(n) for n in re.findall(r"Successful in [0-9.]+s\. (\d+) tests? run", open(log).read()))
    print(f"tests run: {total}, recorded minimum: {expected}")
    if total < expected:
        return [f"{expected - total} fewer tests than .github/test-count; "
                "lower that number in the same change if the removal is intended"]
    return []


def main():
    mode = sys.argv[1] if len(sys.argv) > 1 else "static"
    if mode == "static":
        errors = check_env_reads() + check_agents_size() + check_doc_paths()
    elif mode == "commits":
        errors = check_commits(sys.argv[2])
    elif mode == "test-count":
        errors = check_test_count(sys.argv[2])
    else:
        sys.exit(__doc__)
    for e in errors:
        print(f"lint: {e}")
    sys.exit(1 if errors else 0)


main()
