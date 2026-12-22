#!/usr/bin/env bash
# test.sh — the suites of the workflow library and its editor, twice: under .NET, and compiled to WebAssembly GC and run in Node: the shared one of the core, lib/fsharp-wasm-core/tools/fw/test.sh.
#
#   bash build/test.sh            both
#   bash build/test.sh dotnet     only the .NET run
#   bash build/test.sh wasm       only the WasmGC run  (needs a compiler, wasm-tools and a checkout of fsharp-wasm for the runner)
HERE="$(cd "$(dirname "$0")" && pwd)"
FW_ROOT="$(cd "$HERE/.." && pwd)" exec bash "$HERE/../lib/fsharp-wasm-core/tools/fw/test.sh" tests/Workflow.Tests tests/Workflow.WasmTests "${1:-both}"
