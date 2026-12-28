#!/usr/bin/env bash
# The file access of `fsz run`: a program reaches its working directory and what `--dir` names, nothing else.
#
#   tests/zero/wasm/sandbox.sh        needs fsz built (run.sh builds it), Node 22+, and Wasmtime if on PATH
set -uo pipefail

here=$(cd "$(dirname "$0")" && pwd)
dotnet=${DOTNET_ROOT:+$DOTNET_ROOT/}dotnet
fsz=$here/../../../src/Zero/bin/Release/net10.0/fsz.dll
out=$(mktemp -d)
trap 'rm -r -- "${out:?}"' EXIT

mkdir "$out/work" "$out/outside"
echo -n ours >"$out/work/inside.txt"
echo -n secret >"$out/outside/secret.txt"
ln -s "$out/outside" "$out/work/link"
ln -s "$out/outside/written.txt" "$out/work/dangling"

"$dotnet" "$fsz" build "$here/sandbox/escape.fs" -o "$out/escape.wasm" || exit 1

closed='inside: ours
absolute: denied
dotdot: denied
link: denied
dangling: denied
exists: False
write: denied
mkdir: denied
move: denied
list: denied'

# with the directory named, all of it is reachable; the link still leads through the working directory
opened="inside: ours
absolute: secret
dotdot: secret
link: denied
dangling: denied
exists: True
write: written
mkdir: $out/outside/made
move: moved
list: 3"

engines=(node)
command -v wasmtime >/dev/null && engines+=(wasmtime)
failed=0

check() {
    local engine=$1 name=$2 expected=$3
    shift 3
    rm -rf -- "${out:?}/outside/written.txt" "${out:?}/outside/made" "${out:?}/outside/moved.txt"
    actual=$(cd "$out/work" && FSZ_ENGINE=$engine "$dotnet" "$fsz" run "$@" "$out/escape.wasm" "$out/outside" 2>&1)

    if [ $# -eq 0 ] && [ "$(ls "$out/outside")" != secret.txt ]; then
        actual+=$'\n'"something appeared outside: $(ls "$out/outside")"
    fi

    if [ "$actual" = "$expected" ]; then
        printf '  ok    %-8s %s\n' "$engine" "$name"
    else
        failed=1
        printf '  FAIL  %-8s %s\n%s\n' "$engine" "$name" "$(diff <(echo "$expected") <(echo "$actual"))"
    fi
}

for engine in "${engines[@]}"; do
    check "$engine" closed "$closed"
    check "$engine" opened "$opened" --dir "$out/outside"
done

exit $failed
