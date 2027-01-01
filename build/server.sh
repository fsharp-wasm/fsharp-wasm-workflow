#!/usr/bin/env bash
# server.sh [out-dir] — compile the workflow service to WebAssembly GC for a host of fsharp-wasm-edge: dist/WorkflowServer.wasm (string ABI: exports, so that it also runs where a module is precompiled
# without the JS String Builtins).  wasm-tools must be on the PATH.
set -euo pipefail
ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
OUT="${1:-$ROOT/dist}"; mkdir -p "$OUT"; OUT="$(cd "$OUT" && pwd)"
export WASMGC_STRING_ABI=exports
WORK="$(mktemp -d)"; trap 'rm -rf "$WORK"' EXIT
cd "$ROOT"
dotnet tool restore > /dev/null
dotnet build src/Workflow.Server.Module -c Release --nologo -v q > /dev/null
${FW_WASM:-dotnet fsharp-wasm} src/Workflow.Server.Module --outDir "$WORK" --noCache
wasm-tools validate "$WORK/WorkflowServer.wasm" --features all
! wasm-tools print "$WORK/WorkflowServer.wasm" | grep -q 'import "wasm:js-string"' || { echo "WorkflowServer.wasm imports wasm:js-string: the compiler did not take WASMGC_STRING_ABI=exports" >&2; exit 1; }
cp "$WORK/WorkflowServer.wasm" "$OUT/WorkflowServer.wasm"
echo "built: $OUT/WorkflowServer.wasm ($(wc -c < "$OUT/WorkflowServer.wasm") bytes, string ABI: exports)"
