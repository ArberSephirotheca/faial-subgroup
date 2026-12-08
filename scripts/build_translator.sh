#!/bin/sh
# Build the CUDA translator pinned in third_party/c-to-json into _translator/
# and record its commit in _translator/REVISION. The evaluation harnesses run
# _translator/bin/cu-to-json and refuse it when REVISION is not the pin.
# Needs LLVM/Clang with llvm-config on PATH.
set -eu
root=$(cd "$(dirname "$0")/.." && pwd)
pin=$(git -C "$root" rev-parse HEAD:third_party/c-to-json)
head=$(git -C "$root/third_party/c-to-json" rev-parse HEAD)
if [ "$pin" != "$head" ]; then
  echo "third_party/c-to-json is at $head, but the pin is $pin;" >&2
  echo "run: git submodule update --init third_party/c-to-json" >&2
  exit 1
fi
if [ -n "$(git -C "$root/third_party/c-to-json" status --porcelain --untracked-files=no)" ]; then
  echo "third_party/c-to-json has local changes; the build would not be the pin" >&2
  exit 1
fi
rm -rf "$root/_translator"
make -C "$root/third_party/c-to-json" install DESTDIR="$root/_translator"
echo "$pin" > "$root/_translator/REVISION"
echo "built $pin into $root/_translator"
