#!/usr/bin/env bash
set -euo pipefail

compiler=${1:?Supply the path to rvnc.dll}
export NeoClrBundleRoot=${2:?Supply the neoCLR SDK root}
fixture=$(cd "$(dirname "$0")" && pwd)
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
cp "$fixture/Named.rvn" "$fixture/Named.rvnproj" "$work/"
dotnet "$compiler" neoclr --project "$work/Named.rvnproj"
lib="$NeoClrBundleRoot/lib"
for engine in interpreter jit; do
    "$NeoClrBundleRoot/bin/neoclr" run "$work/bin/neoclr/Named.dll" \
        --execution "$engine" --system "$lib/System.runtime.neox" \
        --object-root "$lib/System.Runtime.dll" --module "$lib/System.Runtime.dll"
done
