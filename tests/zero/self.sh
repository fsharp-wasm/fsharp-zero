#!/usr/bin/env bash
# How far fsz is from compiling itself: `fsz check` on everything fsz is made of (the compiler it references, the IR of
# fsharp-wasm and its own files), with the gaps it names, most frequent first.
#
#   tests/zero/self.sh [out]      needs ./build/build.sh -c Release once, and jq; exits 0 when nothing is missing
set -euo pipefail

root=$(cd "$(dirname "$0")/../.." && pwd)
dotnet=${DOTNET_ROOT:+$DOTNET_ROOT/}dotnet
out=${1:-$(mktemp -d)}
mkdir -p "$out"
out=$(cd "$out" && pwd)
built=$root/artifacts

for project in src/FSharp.Build/FSharp.Build.fsproj src/Zero/fsz.fsproj; do
    "$dotnet" build "$root/$project" -c Release -v q --nologo >"$out/build.log" 2>&1 || { cat "$out/build.log"; exit 1; }
done

# the resource modules, which the build writes while it compiles
for text in FSComp Facilities/UtilsStrings; do
    "$dotnet" msbuild "$root/tests/zero/resources/generate.proj" -t:Generate -nologo \
        -p:Task="$built/bin/FSharp.Build/Release/net10.0/FSharp.Build.dll" \
        -p:Text="$root/src/Compiler/$text.txt" -p:Out="$out/" >"$out/generate.log" 2>&1 || { cat "$out/generate.log"; exit 1; }
done
"$dotnet" fsi "$root/tests/zero/resources/resx.fsx" "$root/src/Compiler/FSStrings.resx" "$out/FSStrings.fs"

sources_of() {
    "$dotnet" msbuild "$1" -getItem:Compile -p:Configuration=Release -p:TargetFramework=net10.0 | jq -r '.Items.Compile[].FullPath'
}

{
    echo "$built/obj/FSharp.Build/Release/net10.0/buildproperties.fs"
    printf '%s\n' "$out"/{FSComp,UtilsStrings}.{fsi,fs} "$out/FSStrings.fs"
    # the interactive shell, with the emitter only it uses, and the test host are not part of fsz; nor are type providers
    sources_of "$root/src/Compiler/FSharp.Compiler.Service.fsproj" | grep -vE '/(Interactive|Legacy)/|/(FSComp|UtilsStrings|ilreflect)\.'
    sources_of "$root/src/Zero/fsz.fsproj"
} >"$out/sources"

defines=()
for name in COMPILER FSZ NET NETCOREAPP NET5_0_OR_GREATER NET6_0_OR_GREATER NET7_0_OR_GREATER NET8_0_OR_GREATER NET9_0_OR_GREATER NET10_0 NET10_0_OR_GREATER NO_TYPEPROVIDERS; do defines+=("--define:$name"); done

mapfile -t sources <"$out/sources"
status=0
"$dotnet" "$root/src/Zero/bin/Release/net10.0/fsz.dll" check "${defines[@]}" --checknulls+ --langversion:preview "${sources[@]}" \
    >"$out/gaps" 2>&1 || status=$?

sed "s#$root/##g" "$out/gaps" | cut -c1-200
awk -v files="${#sources[@]}" '$1 ~ /^[0-9]+$/ { kinds++; places += $1 } END { printf "%d files: %d kinds of gaps at %d places\n", files, kinds, places }' "$out/gaps"
echo "full list: $out/gaps"
exit $status
