# AGENTS.md

Build with `dune build @all` and test with `dune runtest`. The CUDA examples
need `cu-to-json` on `PATH`, built from `third_party/c-to-json`, and the GLSL
examples `glsl-to-json`, built from `glsl-to-json/`, as the README shows. CI (`.github/workflows/ci.yml`) runs the same checks and the lints in
`scripts/lint_repo.py`.

