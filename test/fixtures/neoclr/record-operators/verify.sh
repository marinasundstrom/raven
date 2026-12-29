#!/usr/bin/env bash
set -euo pipefail

: "${NeoClrBundleRoot:?Set NeoClrBundleRoot to the development SDK}"
: "${RAVEN_COMPILER:?Set RAVEN_COMPILER to the experimental rvnc.dll}"
here="$(cd "$(dirname "$0")" && pwd)"
lib="$NeoClrBundleRoot/lib"
dotnet "$RAVEN_COMPILER" neoclr --project "$here/RecordOperators.rvnproj"

expected='value=42, twice=84'
for engine in interpreter jit; do
    actual=$("$NeoClrBundleRoot/bin/neoclr" run "$here/bin/neoclr/RecordOperators.dll" \
        --system "$lib/System.runtime.neox" --object-root "$lib/System.Runtime.dll" \
        --module "$lib/System.Runtime.dll" --execution "$engine")
    if [[ "$actual" != "$expected" ]]; then
        printf 'Unexpected %s record operator result\n%s\n' "$engine" "$actual" >&2
        exit 1
    fi
    printf '%s passed\n' "$engine"
done
