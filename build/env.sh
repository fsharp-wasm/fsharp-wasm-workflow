# source build/env.sh — the environment of a build in this repository: the shared one of the core, lib/fsharp-wasm-core/tools/fw/env.sh (the layers under lib/ and their variables).
#
#   git submodule update --init            # the layers this repository stands on, under lib/
source "$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)/../lib/fsharp-wasm-core/tools/fw/env.sh"
