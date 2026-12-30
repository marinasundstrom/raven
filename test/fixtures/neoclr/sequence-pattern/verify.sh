#!/usr/bin/env bash
set -euo pipefail

: "${NeoClrBundleRoot:?Set NeoClrBundleRoot to the development SDK}"
: "${RAVEN_COMPILER:?Set RAVEN_COMPILER to the experimental rvnc.dll}"
here="$(cd "$(dirname "$0")" && pwd)"
lib="$NeoClrBundleRoot/lib"
dotnet "$RAVEN_COMPILER" neoclr --project "$here/SequenceCheck.rvnproj"

# Index 1 is discarded. The middle segment contains positions 2 and 3.
expected=$'0\n2\n3\n4\n42'
for engine in interpreter jit; do
    actual=$("$NeoClrBundleRoot/bin/neoclr" run "$here/bin/neoclr/SequenceCheck.dll" \
        --system "$lib/System.runtime.neox" --object-root "$lib/System.Runtime.dll" \
        --module "$lib/System.Runtime.dll" --execution "$engine")
    if [[ "$actual" != "$expected" ]]; then
        printf 'Unexpected %s sequence trace\n%s\n' "$engine" "$actual" >&2
        exit 1
    fi
    printf '%s passed\n' "$engine"
done
