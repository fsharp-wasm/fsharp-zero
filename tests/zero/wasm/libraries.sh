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

# a registry of the WasmGC host is left out: the suites are run directly
. "$root/tests/zero/wasm/projects.sh"
sources=("$core/FSharp.Wasm.Core/Interop.fs")
mapfile -t -O 1 sources < <(FSHARP_WASM_CORE_DIR=$core project_sources "$tests"/*.fsproj | grep -v '/WasmTests\.fs$')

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
