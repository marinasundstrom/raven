#!/usr/bin/env bash
set -euo pipefail

: "${NeoClrBundleRoot:?Set NeoClrBundleRoot to the development SDK}"
: "${RAVEN_COMPILER:?Set RAVEN_COMPILER to the experimental rvnc.dll}"
here="$(cd "$(dirname "$0")" && pwd)"
lib="$NeoClrBundleRoot/lib"
dotnet "$RAVEN_COMPILER" neoclr --project "$here/Chain.rvnproj"
for engine in interpreter jit; do
    "$NeoClrBundleRoot/bin/neoclr" run "$here/bin/neoclr/Chain.dll" \
        --system "$lib/System.runtime.neox" --object-root "$lib/System.Runtime.dll" \
        --module "$lib/System.Runtime.dll" --execution "$engine"
done
