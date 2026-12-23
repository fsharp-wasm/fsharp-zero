#!/usr/bin/env bash
# fsz on a real program: the test programs of fsharp-wasm-graphics, each compared with .NET like a case of run.sh.
#
#   tests/zero/wasm/graphics.sh      needs what run.sh needs, and fsharp-wasm-graphics beside this repository
#                                    (FSHARP_GRAPHICS_DIR)
set -euo pipefail

here=$(cd "$(dirname "$0")" && pwd)
graphics=${FSHARP_GRAPHICS_DIR:-$here/../../../../fsharp-wasm-graphics}

# the suites that need no host library (FSharp.Wasm.*, Fable, Skia)
suites=(Wasm Widget Charts Interact Diagrams Plot)

projects=()

for suite in "${suites[@]}"; do
    project=("$graphics/tests/FSharp.Graphics.$suite"Test*/*.fsproj)
    projects+=("${project[0]}")
done

exec "$here/run.sh" "${projects[@]}"
