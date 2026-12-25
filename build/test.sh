#!/usr/bin/env bash
# test.sh — the suites of the workflow library and its editor, twice: under .NET, and compiled to WebAssembly GC and run in Node.
#
#   bash build/test.sh            both
#   bash build/test.sh dotnet     only the .NET run
#   bash build/test.sh wasm       only the WasmGC run  (the compiler is the tool of .config/dotnet-tools.json; wasm-tools on the PATH; the runner of the module is tests/Wasm/run.mjs of a checkout of
#                                 fsharp-wasm, named by FSHARP_WASM_DIR: the CI checks out the release tag of it)
set -euo pipefail
ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
MODE="${1:-both}"
cd "$ROOT"

# suite <tests> <wasm tests, or - for a suite that is not compiled>
suite() {
  if [[ $MODE == both || $MODE == dotnet ]]; then
    echo "==> .NET: $1"
    dotnet run --project "$1/$(basename "$1").fsproj" -c Release --nologo -v q
  fi
  if [[ $2 != - && ($MODE == both || $MODE == wasm) ]]; then
    echo "==> WebAssembly GC: $2"
    bash build/compile.sh "$2" dist/tests
    node "${FSHARP_WASM_DIR:?FSHARP_WASM_DIR: a checkout of fsharp-wasm; its tests/Wasm/run.mjs runs the module}/tests/Wasm/run.mjs" dist/tests/WasmTests.wasm
  fi
}
suite tests/Workflow.Tests tests/Workflow.WasmTests
