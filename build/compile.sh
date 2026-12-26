#!/usr/bin/env bash
# compile.sh <project-dir> <out-dir> — compile one project to WebAssembly GC with fsharp-wasm (the .NET tool of .config/dotnet-tools.json), and validate the module.
# wasm-tools must be on the PATH.
set -euo pipefail
ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
PROJECT="$(cd "$1" && pwd)"; mkdir -p "$2"; OUT="$(cd "$2" && pwd)"
command -v wasm-tools >/dev/null || { echo "wasm-tools not found (cargo install wasm-tools)" >&2; exit 1; }
cd "$ROOT"
dotnet tool restore > /dev/null
# the compiler wants the reference assemblies of the project references on disk: a build of the project under .NET makes them (a clean checkout has none)
dotnet build "$PROJECT" -c Release --nologo -v q > /dev/null
${FW_WASM:-dotnet fsharp-wasm} "$PROJECT" --outDir "$OUT" --noCache
for f in "$OUT"/*.wasm; do wasm-tools validate "$f" --features all; echo "built: $f ($(wc -c < "$f") bytes)"; done
