#!/usr/bin/env bash
set -euo pipefail

: "${NeoClrBundleRoot:?Set NeoClrBundleRoot to the development SDK}"
: "${RAVEN_COMPILER:?Set RAVEN_COMPILER to the experimental rvnc.dll}"
here="$(cd "$(dirname "$0")" && pwd)"
lib="$NeoClrBundleRoot/lib"
dotnet "$RAVEN_COMPILER" neoclr --project "$here/Chain.rvnproj"

run_chain() {
    local engine="$1"
    shift
    "$NeoClrBundleRoot/bin/neoclr" run "$here/bin/neoclr/Chain.dll" \
        --system "$lib/System.runtime.neox" --object-root "$lib/System.Runtime.dll" \
        --module "$lib/System.Runtime.dll" --execution "$engine" "$@"
}

for engine in interpreter jit; do
    run_chain "$engine"
    status=0
    diagnostic=$(run_chain "$engine" -- fail 2>&1 >/dev/null) || status=$?
    if [[ $status != 1 || "$diagnostic" != *$'Configuring endpoint\nCaused by: duplicate'* ]]; then
        printf 'Unexpected %s failure (exit %s)\n%s\n' "$engine" "$status" "$diagnostic" >&2
        exit 1
    fi
done
