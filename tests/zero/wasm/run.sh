#!/usr/bin/env bash
# Differential test of fsz: every case runs on .NET and as WebAssembly GC, and stdout and the exit code must agree.
#
#   tests/zero/wasm/run.sh [case]...      needs ./build/build.sh -c Release once, Node 22+, and Wasmtime if on PATH
set -uo pipefail

here=$(cd "$(dirname "$0")" && pwd)
root=$(cd "$here/../../.." && pwd)
dotnet=${DOTNET_ROOT:+$DOTNET_ROOT/}dotnet
fsc=$root/artifacts/bin/fsc/Release/net10.0/fsc.dll
core=$root/artifacts/bin/fsc/Release/net10.0/FSharp.Core.dll
fsz=$root/src/Zero/bin/Release/net10.0/fsz.dll
out=${OUT:-$(mktemp -d)}
mkdir -p "$out"

"$dotnet" build "$root/src/Zero/fsz.fsproj" -c Release -v q --nologo >"$out/build.log" 2>&1 || { cat "$out/build.log"; exit 1; }

runtime=$("$dotnet" --list-runtimes | awk '/^Microsoft.NETCore.App 10\./ { v = $2 } END { print v }')
config="{\"runtimeOptions\":{\"tfm\":\"net10.0\",\"framework\":{\"name\":\"Microsoft.NETCore.App\",\"version\":\"$runtime\"}}}"
cp "$core" "$out/"

# the reference assemblies of the runtime the .NET side runs on
home=$(dirname "$(command -v "$dotnet" | xargs readlink -f)")
pack=$(ls -d "$home"/packs/Microsoft.NETCore.App.Ref/10.*/ref/net10.0 | tail -1)
printf -- '--noframework\n--targetprofile:netcore\n--target:exe\n--nologo\n-r:%s\n' "$core" "$pack"/*.dll >"$out/fsc.rsp"

engines=(node)
command -v wasmtime >/dev/null && engines+=(wasmtime)

run_wasm() {
    case $1 in
    node) node --no-warnings --experimental-wasm-exnref "$here/node.mjs" "$2" ;;
    wasmtime) wasmtime run -W gc=y,function-references=y,exceptions=y "$2" ;;
    esac
}

# a case is a file, or a directory of files compiled in the order of their names
cases=("$@")
[ ${#cases[@]} -eq 0 ] && cases=("$here"/cases/*)
passed=0
failed=0

for case in "${cases[@]}"; do
    name=$(basename "$case" .fs)
    sources=("$case")
    [ -d "$case" ] && sources=("$case"/*.fs)
    problem=

    if ! "$dotnet" "$fsc" "@$out/fsc.rsp" "${sources[@]}" -o:"$out/$name.dll" >"$out/$name.fsc" 2>&1; then
        problem="fsc: $(grep -m3 error "$out/$name.fsc")"
    elif ! "$dotnet" "$fsz" build "${sources[@]}" -o "$out/$name.wasm" >"$out/$name.fsz" 2>&1; then
        problem="fsz: $(head -3 "$out/$name.fsz")"
    else
        echo "$config" >"$out/$name.runtimeconfig.json"
        # in a subshell, so that the shell does not report an abort of its own
        ("$dotnet" "$out/$name.dll" >"$out/$name.net"; exit $?) 2>/dev/null
        expected=$?
        for engine in "${engines[@]}"; do
            run_wasm "$engine" "$out/$name.wasm" >"$out/$name.$engine" 2>"$out/$name.$engine.err"
            actual=$?
            if [ $actual -ne $expected ] || ! cmp -s "$out/$name.net" "$out/$name.$engine"; then
                problem="$engine: exit $actual (.NET $expected)
$(diff "$out/$name.net" "$out/$name.$engine" | head -8)
$(grep -m3 -i error "$out/$name.$engine.err")"
                break
            fi
        done
    fi

    if [ -z "$problem" ]; then
        passed=$((passed + 1))
        printf '  ok    %-20s %6s bytes\n' "$name" "$(stat -c %s "$out/$name.wasm")"
    else
        failed=$((failed + 1))
        printf '  FAIL  %s\n%s\n' "$name" "$problem"
    fi
done

echo "$passed passed, $failed failed (${engines[*]}), artifacts in $out"
[ $failed -eq 0 ]
