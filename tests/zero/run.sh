#!/usr/bin/env bash
# The termination check: the compiler of this tree rejects exactly the `bad…` functions; the SDK's compiler accepts the whole file.
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
fsc=${1:-$here/../../artifacts/bin/fsc/Release/net10.0/fsc.dll}
[ -f "$fsc" ] || { echo "no compiler at $fsc (./build/build.sh -c Release)"; exit 1; }

build() { dotnet build "$here/Termination.fsproj" --no-incremental -v q -nologo "$@" 2>&1; }

build >/dev/null || { echo "FAIL: standard F# does not compile the cases"; exit 1; }

log=$(build "-p:DotnetFscCompilerPath=$fsc" || true)
expected=$(grep -oE '\bbad[A-Za-z]+' "$here/Termination.fs" | sort -u)
reported=$(grep -oE "error FS389[12]: '[A-Za-z]+'" <<<"$log" | grep -oE "'[A-Za-z]+'" | tr -d "'" | sort -u || true)
other=$(grep -E 'error [A-Z]+[0-9]+' <<<"$log" | grep -vE 'error FS389[12]' | sort -u || true)

if [ -n "$other" ]; then echo "FAIL: other errors"; echo "$other"; exit 1; fi
if ! diff <(echo "$expected") <(echo "$reported"); then echo "FAIL: < expected to be rejected, > rejected"; exit 1; fi
echo "termination: $(wc -l <<<"$expected") rejected as expected, $(grep -cE '\b(let( rec)?|member this\.)\s*(rec )?ok[A-Z]' "$here/Termination.fs") accepted"
