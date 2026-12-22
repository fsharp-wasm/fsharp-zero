#!/usr/bin/env bash
# The micro benchmarks of fsharp-wasm (tests/Bench/Bench.fs) built three ways: .NET (Release), fsharp-wasm and fsz.
#
#   tests/zero/wasm/bench.sh      needs ./build/build.sh -c Release once, Node 22+, and a checkout of fsharp-wasm
#                                 beside this one (FSHARP_WASM_DIR) with what its tests/Bench/run.sh needs
set -euo pipefail

here=$(cd "$(dirname "$0")" && pwd)
root=$(cd "$here/../../.." && pwd)
dotnet=${DOTNET_ROOT:+$DOTNET_ROOT/}dotnet
fsz=$root/src/Zero/bin/Release/net10.0/fsz.dll
sibling=$(cd "${FSHARP_WASM_DIR:-$root/../fsharp-wasm}" && pwd)
bench=$sibling/tests/Bench
out=${OUT:-$(mktemp -d)}
mkdir -p "$out"

"$dotnet" build "$root/src/Zero/fsz.fsproj" -c Release -v q --nologo >"$out/build.log" 2>&1 || { cat "$out/build.log"; exit 1; }

# .NET and fsharp-wasm, measured by the suite that owns the benchmarks
bash "$bench/run.sh" >"$out/sibling.log" 2>&1 || { tail -20 "$out/sibling.log"; exit 1; }

# one program for each benchmark, so that a module can be timed as a whole, and one with all of them for its size
program() { printf 'module Main\n\n[<EntryPoint>]\nlet main _ =\n%s    0\n' "$1" >"$out/Main.fs"; }
all=
status=0

printf '%-16s %10s %14s %10s %12s\n' benchmark ".NET ms" "fsharp-wasm ms" "fsz ms" "fsz bytes"

while read -r name size; do
    call="    printfn \"%d\" (Bench.$name $size)"$'\n'
    all+=$call
    program "$call"
    "$dotnet" "$fsz" build "$bench/Bench.fs" "$out/Main.fs" -o "$out/$name.wasm"
    read -r checksum ms < <(node --no-warnings --experimental-wasm-exnref "$here/bench.mjs" "$out/$name.wasm")
    read -r _ expected net < <(grep "^$name " "$bench/output/dotnet.txt")
    read -r _ _ other < <(grep "^$name " "$bench/output/wasm.txt")
    note=
    [ "$checksum" = "$expected" ] || { note="  CHECKSUM $expected ≠ $checksum"; status=1; }
    printf '%-16s %10s %14s %10s %12s%s\n' "$name" "$net" "$other" "$ms" "$(stat -c %s "$out/$name.wasm")" "$note"
done < <(grep -oP '"bench_\w+", \d+' "$bench/Program.fs" | tr -d '",')

program "$all"
"$dotnet" "$fsz" build "$bench/Bench.fs" "$out/Main.fs" -o "$out/all.wasm"
echo
echo "all benchmarks in one module: fsharp-wasm $(stat -c %s "$bench/Bench.wasm") bytes, fsz $(stat -c %s "$out/all.wasm") bytes"
exit $status
