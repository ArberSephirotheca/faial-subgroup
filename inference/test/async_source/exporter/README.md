# Storage-preserving native exporter

The asynchronous native frontend requires an explicit `hasLocalStorage` boolean
for local declarations before C-to-D normalization. Absence is unsupported; it
must never mean automatic storage. `false` covers static and other nonautomatic
storage. Shared allocations remain identified by their CUDA shared attribute.

`has-local-storage.patch` is the isolated change from this investigation. It
calls Clang's `VarDecl::hasLocalStorage()` and emits both boolean values.
`source-provenance.json` records the exporter checkout HEAD and hashes before
and after this change. The existing workspace already contained compatibility
and export changes in three C++ source/header files; these are preserved in
`preexisting-working-tree.patch` solely to reproduce the build. They are not
new contributions of this change. After building, only the isolated four-line
insertion was removed from that checkout; all three preexisting source hashes
were checked against the saved originals. No commit or reset was made there.

To reproduce from the recorded HEAD, create a separate clean checkout of the
exporter, apply `preexisting-working-tree.patch`, then apply
`has-local-storage.patch`. On this macOS environment the build uses LLVM20:

```sh
cmake -S /path/to/patched-exporter -B /path/to/new-build \
  -DCMAKE_BUILD_TYPE=Release \
  -DLLVM_CONFIG_EXECUTABLE=/opt/homebrew/opt/llvm@20/bin/llvm-config \
  -DLLVM_CONFIG=/opt/homebrew/opt/llvm@20/bin/llvm-config \
  -DCMAKE_C_COMPILER=/opt/homebrew/opt/llvm@20/bin/clang \
  -DCMAKE_CXX_COMPILER=/opt/homebrew/opt/llvm@20/bin/clang++ \
  -DCMAKE_INSTALL_PREFIX=/path/to/new-toolchain
cmake --build /path/to/new-build --target c-to-json -j 2
cmake --install /path/to/new-build
python3 test_storage.py /path/to/new-toolchain/bin/cu-to-json
```

Place LLVM20's `bin` directory first on `PATH` while configuring, so the existing
build system records the matching Clang builtin include directory. Use a new
install prefix: historical baseline tools and their header hashes must remain
unchanged. This investigation uses `artifact/toolchain-async-storage`.

The regression contains real CUDA automatic/static declarations and a static
loop induction variable. Before the patch the exporter omits their storage
difference; the metadata test fails. Native static-loop verification must also
return Unknown after frontend admission is enforced, independently of this
exporter-only test.
