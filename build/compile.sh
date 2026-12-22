#!/usr/bin/env bash
# compile.sh <project-dir> <out-dir> — compile one project to WebAssembly GC with fsharp-wasm: the shared one of the core, lib/fsharp-wasm-core/tools/fw/compile.sh (it says which compiler it takes).
HERE="$(cd "$(dirname "$0")" && pwd)"
FW_ROOT="$(cd "$HERE/.." && pwd)" exec bash "$HERE/../lib/fsharp-wasm-core/tools/fw/compile.sh" "$@"
