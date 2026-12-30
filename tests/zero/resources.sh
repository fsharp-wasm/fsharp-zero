#!/usr/bin/env bash
# The resource texts without resources and reflection (FSZ): what the generator writes must say what the resources say.
#
#   tests/zero/resources.sh      needs ./build/build.sh -c Release once
set -euo pipefail

root=$(cd "$(dirname "$0")/../.." && pwd)
dotnet=${DOTNET_ROOT:+$DOTNET_ROOT/}dotnet
here=$root/tests/zero/resources
fsc=$root/artifacts/bin/fsc/Release/net10.0
out=${OUT:-$(mktemp -d)}
mkdir -p "$out"

"$dotnet" build "$root/src/FSharp.Build/FSharp.Build.fsproj" -c Release -v q --nologo >"$out/build.log" 2>&1 || { cat "$out/build.log"; exit 1; }
"$dotnet" msbuild "$here/generate.proj" -t:Generate -nologo -p:Task="$root/artifacts/bin/FSharp.Build/Release/net10.0/FSharp.Build.dll" -p:Out="$out/" >"$out/generate.log" 2>&1 ||
    { cat "$out/generate.log"; exit 1; }
"$dotnet" fsi "$here/resx.fsx" "$root/src/Compiler/FSStrings.resx" "$out/FSStrings.fs"

home=$(dirname "$(command -v "$dotnet" | xargs readlink -f)")
pack=$(ls -d "$home"/packs/Microsoft.NETCore.App.Ref/10.*/ref/net10.0 | tail -1)
printf -- '-r:%s\n' "$fsc/FSharp.Core.dll" "$pack"/*.dll >"$out/fsc.rsp"

"$dotnet" "$fsc/fsc.dll" -a --nologo --noframework --targetprofile:netcore "@$out/fsc.rsp" --define:FSZ --checknulls+ -o:"$out/compiled.dll" "$out/FSComp.fsi" "$out/FSComp.fs" "$out/FSStrings.fs" >"$out/fsc.log" 2>&1 ||
    { grep -m5 error "$out/fsc.log"; exit 1; }

cp "$fsc/FSharp.Core.dll" "$out/"
"$dotnet" fsi "$here/compare.fsx" "$root/artifacts/bin/FSharp.Compiler.Service/Release/net10.0/FSharp.Compiler.Service.dll" "$out/compiled.dll"
