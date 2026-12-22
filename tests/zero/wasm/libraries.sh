#!/usr/bin/env bash
# fsz on a real program: the libraries of fsharp-wasm-core and their own test suites, compiled from their project files.
#
#   tests/zero/wasm/libraries.sh      needs ./build/build.sh -c Release once, and: git submodule update --init --recursive
set -euo pipefail

root=$(cd "$(dirname "$0")/../../.." && pwd)
dotnet=${DOTNET_ROOT:+$DOTNET_ROOT/}dotnet
fsz=$root/src/Zero/bin/Release/net10.0/fsz.dll
core=$root/vendor/fsharp-wasm-core
tests=$core/tests/FSharp.Wasm.Libs.WasmTests
out=${OUT:-$(mktemp -d)}
mkdir -p "$out"

[ -f "$core/lib/wasmecto/src/Wasmecto.fsproj" ] ||
    { echo "missing submodules: git submodule update --init --recursive vendor/fsharp-wasm-core" >&2; exit 1; }

"$dotnet" build "$root/src/Zero/fsz.fsproj" -c Release -v q --nologo >"$out/build.log" 2>&1 || { cat "$out/build.log"; exit 1; }

# the Include paths of one kind of item of a project file
items() { grep -oP "<$1 Include=\"\K[^\"]+" "$2" | sed "s#\\\\#/#g; s#\$(FSHARP_WASM_CORE_DIR)#$core#" || true; }

# the sources of a project, after those of the projects it references; a registry of the WasmGC host is left out
declare -A visited
sources=("$core/FSharp.Wasm.Core/Interop.fs")

project() {
    local path directory item
    path=$(realpath "$1")
    [ -n "${visited[$path]:-}" ] && return
    visited[$path]=1
    directory=$(dirname "$path")

    for item in $(items ProjectReference "$path"); do project "$(cd "$directory" && realpath "$item")"; done
    for item in $(items Compile "$path" | grep -v '^WasmTests.fs$'); do sources+=("$(cd "$directory" && realpath "$item")"); done
}

project "$tests"/*.fsproj

# every suite the test project registers, run directly
suites=$(grep -oP 'FSharp\.Wasm\.Libs\.\w+\.suites' "$tests/WasmTests.fs" | paste -sd@ | sed 's/@/ @ /g')
printf 'module Main\n\n[<EntryPoint>]\nlet main _ = Wasmecto.Runner.runAll (printfn "%%s") (%s)\n' "$suites" >"$out/Main.fs"

"$dotnet" "$fsz" build "${sources[@]}" "$out/Main.fs" -o "$out/libraries.wasm"

engines=(node)
command -v wasmtime >/dev/null && engines+=(wasmtime)

for engine in "${engines[@]}"; do
    FSZ_ENGINE=$engine "$dotnet" "$fsz" run "$out/libraries.wasm" >"$out/$engine.tap" ||
        { grep -A4 '^not ok' "$out/$engine.tap" | head -30; echo "$engine: the suites failed, see $out/$engine.tap" >&2; exit 1; }
    printf '  ok    %-10s %s  (%s sources, %s bytes)\n' "$engine" "$(tail -1 "$out/$engine.tap")" "${#sources[@]}" "$(stat -c %s "$out/libraries.wasm")"
done
