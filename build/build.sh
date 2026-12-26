#!/usr/bin/env bash
# build.sh — compile the workflow editor to WebAssembly GC:  dist/WorkflowApp.wasm
#
#   bash build/build.sh [--out dist]
#
# The compiler is the .NET tool of .config/dotnet-tools.json (FSharp.Wasm.Cli, command `fsharp-wasm`), restored here; `wasm-tools` must be on the PATH.  The page that runs the module: web/index.html (bash build/serve.sh).
set -euo pipefail

ROOT="$(cd "$(dirname "$0")/.." && pwd)"
OUT="$ROOT/dist"
while [[ $# -gt 0 ]]; do
  case $1 in
    --out) mkdir -p "$2"; OUT="$(cd "$2" && pwd)"; shift 2 ;;
    *) echo "unknown argument: $1" >&2; exit 1 ;;
  esac
done
command -v wasm-tools >/dev/null || { echo "wasm-tools not found (cargo install wasm-tools)" >&2; exit 1; }

mkdir -p "$OUT"
# the compiler wants the reference assemblies of the project references on disk
dotnet build "$ROOT/src/Workflow.Editor/Workflow.Editor.fsproj" -c Release --nologo -v q >/dev/null

PROJECT="$ROOT/src/Workflow.Browser"
cd "$ROOT"
dotnet tool restore > /dev/null
${FW_WASM:-dotnet fsharp-wasm} "$PROJECT" --outDir "$OUT" --noCache
wasm-tools validate "$OUT/WorkflowApp.wasm" --features all
echo "built: $OUT/WorkflowApp.wasm ($(wc -c < "$OUT/WorkflowApp.wasm") bytes)"
