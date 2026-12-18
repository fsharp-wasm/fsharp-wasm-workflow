# source build/env.sh — the environment of a build in this repository.
#
#   git submodule update --init lib/graphics lib/gui lib/runtime lib/fsharp-wasm-core lib/wasmecto
#
# fsharp-wasm-graphics finds the FSharp.Wasm.Core sources (the F# base library every program compiled by fsharp-wasm is built with)
# through FSHARP_WASM_CORE_DIR; here they are the `lib/fsharp-wasm-core` submodule.
# FSHARP_GRAPHICS_DIR: the same for fsharp-wasm-graphics, so that fsharp-wasm-gui (which has a copy of it below itself) builds against this one and the assembly names stay unique.
# The compiler is not a submodule: build/build.sh takes a release binary (FSHARP_WASM_BIN) or a checkout (FSHARP_WASM_DIR).
_root="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
export FSHARP_WASM_CORE_DIR="${FSHARP_WASM_CORE_DIR:-$_root/lib/fsharp-wasm-core}"
export FSHARP_GRAPHICS_DIR="${FSHARP_GRAPHICS_DIR:-$_root/lib/graphics}"
unset _root
