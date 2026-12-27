#!/usr/bin/env bash
set -euo pipefail

: "${NeoClrBundleRoot:?Set NeoClrBundleRoot to the development SDK}"
: "${RAVEN_COMPILER:?Set RAVEN_COMPILER to the experimental rvnc.dll}"
here="$(cd "$(dirname "$0")" && pwd)"
lib="$NeoClrBundleRoot/lib"
dotnet "$RAVEN_COMPILER" neoclr --project "$here/DeconstructCheck.rvnproj"

expected=$'42\n42'
for engine in interpreter jit; do
    actual=$("$NeoClrBundleRoot/bin/neoclr" run "$here/bin/neoclr/DeconstructCheck.dll" \
        --system "$lib/System.runtime.neox" --object-root "$lib/System.Runtime.dll" \
        --module "$lib/System.Runtime.dll" --execution "$engine")
    if [[ "$actual" != "$expected" ]]; then
        printf 'Unexpected %s deconstruction result\n%s\n' "$engine" "$actual" >&2
        exit 1
    fi
    printf '%s passed\n' "$engine"
done
