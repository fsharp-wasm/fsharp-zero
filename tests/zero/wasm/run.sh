#!/usr/bin/env bash
# Differential test of fsz: every case runs on .NET and as WebAssembly GC, and stdout and the exit code must agree.
# A case is a file, a directory of files compiled in the order of their names (signatures ahead), or a project file.
# A case in `.fsz` runs on .NET through the same compiler, with the library its `when` clauses stand for.
# A file of `rejected/` must not build; its first line says what fsz has to report.
#
#   tests/zero/wasm/run.sh [case]...      needs ./build/build.sh -c Release once, Node 22+, and Wasmtime if on PATH
# `ENGINES=native` runs the cases as native programs instead (needs clang), and says what each leaves allocated;
# with `FSZ_RC_CHECK=1` also under valgrind, so that a reference counted wrong fails the case
set -uo pipefail

here=$(cd "$(dirname "$0")" && pwd)
root=$(cd "$here/../../.." && pwd)
dotnet=${DOTNET_ROOT:+$DOTNET_ROOT/}dotnet
fsc=$root/artifacts/bin/fsc/Release/net10.0/fsc.dll
core=$root/artifacts/bin/fsc/Release/net10.0/FSharp.Core.dll
fsz=$root/src/Zero/bin/Release/net10.0/fsz.dll
out=${OUT:-$(mktemp -d)}
mkdir -p "$out"
out=$(cd "$out" && pwd)

"$dotnet" build "$root/src/Zero/fsz.fsproj" -c Release -v q --nologo >"$out/build.log" 2>&1 || { cat "$out/build.log"; exit 1; }

runtime=$("$dotnet" --list-runtimes | awk '/^Microsoft.NETCore.App 10\./ { v = $2 } END { print v }')
config="{\"runtimeOptions\":{\"tfm\":\"net10.0\",\"framework\":{\"name\":\"Microsoft.NETCore.App\",\"version\":\"$runtime\"}}}"
cp "$core" "$out/"

# the reference assemblies of the runtime the .NET side runs on
home=$(dirname "$(command -v "$dotnet" | xargs readlink -f)")
pack=$(ls -d "$home"/packs/Microsoft.NETCore.App.Ref/10.*/ref/net10.0 | tail -1)
printf -- '--noframework\n--targetprofile:netcore\n--target:exe\n--nologo\n-r:%s\n' "$core" "$pack"/*.dll >"$out/fsc.rsp"

# what a case reads from the environment
export FSZ_CASE_VARIABLE='grün = ✓'
# and what its `main` is given
arguments=(one 'two words' 'ü')

# and reads from standard input: lines of several kinds, and more than one read takes, with characters of several bytes
{ printf 'first line\ngrün €\r\nthird\n'; for i in $(seq 1 4000); do printf 'zeile %d äöü€😀 ' "$i"; done; printf '\nthe last one'; } >"$out/stdin"

# every run of a case starts in the same directory, empty
fresh() { rm -rf "$out/$1.work" && mkdir "$out/$1.work" && cd "$out/$1.work"; }

engines=(node)
command -v wasmtime >/dev/null && engines+=(wasmtime)
[ -n "${ENGINES:-}" ] && read -ra engines <<<"$ENGINES"

. "$here/projects.sh"
cases=("$@")
[ ${#cases[@]} -eq 0 ] && cases=("$here"/cases/* "$here"/rejected/*)
passed=0
failed=0

for case in "${cases[@]}"; do
    name=$(basename "$case")
    name=${name%.fs} name=${name%.fsz} name=${name%.fsproj}
    sources=("$case")
    # a directory: its files in the order of their names, each after its signature
    [ -d "$case" ] && { sources=(); for f in "$case"/*.fs; do [ -f "${f}i" ] && sources+=("${f}i"); sources+=("$f"); done; }
    [[ $case == *.fsproj ]] && mapfile -t sources < <(project_sources "$case")
    oracle=()
    [[ $case == *.fsz ]] && oracle=("$root/src/Zero/prelude/31_refinements.fs")
    # options of fsz that the case is built with: `// fsz: --trust-proofs`
    read -ra options <<<"$([ -d "$case" ] || sed -n 's#^// fsz: ##p' "$case")"
    problem=

    if [[ $case == */rejected/* ]]; then
        expected=$(sed -n '1s#^// expect: ##p' "$case")

        if "$dotnet" "$fsz" build "$case" -o "$out/$name.wasm" >"$out/$name.fsz" 2>&1; then
            problem="fsz built it"
        elif ! grep -qF -- "$expected" "$out/$name.fsz"; then
            problem="expected: $expected
$(head -3 "$out/$name.fsz")"
        fi
    elif ! "$dotnet" "$fsc" "@$out/fsc.rsp" "${oracle[@]}" "${sources[@]}" -o:"$out/$name.dll" >"$out/$name.fsc" 2>&1; then
        problem="fsc: $(grep -m3 error "$out/$name.fsc")"
    elif ! "$dotnet" "$fsz" build "${options[@]}" "${sources[@]}" -o "$out/$name.wasm" >"$out/$name.fsz" 2>&1; then
        problem="fsz: $(head -3 "$out/$name.fsz")"
    else
        echo "$config" >"$out/$name.runtimeconfig.json"
        # in a subshell, so that the shell does not report an abort of its own
        (fresh "$name" && "$dotnet" "$out/$name.dll" "${arguments[@]}" <"$out/stdin" >"$out/$name.net"; exit $?) 2>/dev/null
        expected=$?
        for engine in "${engines[@]}"; do
            if [ "$engine" = native ]; then
                if ! "$dotnet" "$fsz" build --native "${options[@]}" "${sources[@]}" -o "$out/$name.exe" >"$out/$name.build" 2>"$out/$name.native.err"; then
                    problem="native: $(cat "$out/$name.build" "$out/$name.native.err" | grep -m3 -E 'error|Exception|fsz:' | cut -c1-300)"
                    break
                fi
                (fresh "$name" && FSZ_RC_STATS=1 ${FSZ_RC_CHECK:+valgrind --error-exitcode=99 --leak-check=no -q} "$out/$name.exe" "${arguments[@]}" <"$out/stdin" >"$out/$name.$engine" 2>"$out/$name.$engine.err"; exit $?) 2>/dev/null
            else
                (fresh "$name" && FSZ_ENGINE=$engine "$dotnet" "$fsz" run "$out/$name.wasm" "${arguments[@]}" <"$out/stdin" >"$out/$name.$engine" 2>"$out/$name.$engine.err")
            fi
            actual=$?
            # `// native: checked f` and `unchecked g`: does the function test an index against its array
            if [ $engine = native ]; then
                for kind in checked unchecked; do
                    for function in $([ -d "$case" ] || sed -n "s#^// native: $kind ##p" "$case"); do
                        found=unchecked
                        awk "/^define .*@\"f\\.$function\\\$/,/^}/" "$out/$name.exe.ll" | grep -q trap.index && found=checked
                        [ $found = $kind ] || problem="native: $function is $found"
                    done
                done
                [ -z "$problem" ] || break
            fi
            # `// native: explains <text>` lines name what `--explain` has to say; asking changes no code
            if [ $engine = native ] && [ ! -d "$case" ] && grep -q '^// native: explains ' "$case"; then
                for format in text json; do
                    "$dotnet" "$fsz" build --native "--explain$([ $format = json ] && echo =json)" "${options[@]}" "${sources[@]}" -o "$out/$name.told" >"$out/$name.$format" 2>/dev/null
                    cmp -s "$out/$name.exe.ll" "$out/$name.told.ll" || problem="native: another program with --explain"
                done
                python3 -I -c 'import json, sys; cells = json.load(open(sys.argv[1]))["cells"]; assert cells and all(c["rung"] and c["because"] for c in cells)' "$out/$name.json" 2>/dev/null || problem="native: --explain=json has no cells with a rung and a reason"
                while IFS= read -r told; do
                    grep -qF -- "$told" "$out/$name.text" || problem="native: --explain does not say '$told'"
                done < <(sed -n 's|^// native: explains ||p' "$case")
                [ -z "$problem" ] || break
            fi
            # `// native: walks under N`: what the cycle collector looked at, all collections together
            limit=$(sed -n 's|^// native: walks under ||p' "$case")
            if [ $engine = native ] && [ -n "$limit" ] && ! { walked=$(sed -n 's/^cycles: \([0-9]*\) walked$/\1/p' "$out/$name.native.err") && [ "${walked:-0}" -lt "$limit" ]; }; then
                problem="native: the collector walked $walked objects, $limit at most"
                break
            fi
            # `// native: allocates under N`: the cells made, new ones and reused
            limit=$(sed -n 's|^// native: allocates under ||p' "$case" 2>/dev/null)
            if [ $engine = native ] && [ -n "$limit" ] && ! { made=$(sed -n 's/^rc: \([0-9]*\) allocated.*/\1/p' "$out/$name.native.err") && [ "${made:-$limit}" -lt "$limit" ]; }; then
                problem="native: $made cells allocated, under $limit expected"
                break
            fi
            # a case that says `// native: reuses` has to build into cells it took apart
            if [ $engine = native ] && grep -q '^// native: reuses' "$case" && ! grep -q ' [1-9][0-9]* reused' "$out/$name.native.err"; then
                problem="native: no cell was reused"
                break
            fi
            # a native program that ends well has given back every cell, those that reached themselves too
            if [ $engine = native ] && [ $actual -eq 0 ] && ! grep -q '^rc: .* 0 live$' "$out/$name.native.err"; then
                problem="native: $(grep -m1 '^rc:' "$out/$name.native.err")"
                break
            fi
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

        if [[ $case == */rejected/* ]]; then
            printf '  ok    %-20s rejected\n' "$name"
        else
            printf '  ok    %-20s %6s bytes\n' "$name" "$(stat -c %s "$out/$name.wasm")"
        fi
    else
        failed=$((failed + 1))
        printf '  FAIL  %s\n%s\n' "$name" "$problem"
    fi
done

echo "$passed passed, $failed failed (${engines[*]}), artifacts in $out"
[ $failed -eq 0 ]
