#!/usr/bin/env bash
# Run with a native-enabled rvnc and neoCLR SDK.
set -eu
: "${NeoClrBundleRoot:?Set NeoClrBundleRoot to a native development SDK}"
cd "$(dirname "$0")"
rvnc=${RVNC:-rvnc}
runtime=${NEOCLR:-neoclr}
lib="$NeoClrBundleRoot/lib"
"$rvnc" neoclr --project provider/CatalogueContract.rvnproj --no-build-references
"$rvnc" neoclr --project consumer/CatalogueConsumer.rvnproj --no-build-references
"$runtime" run consumer/bin/neoclr/CatalogueConsumer.dll --execution interpreter \
    --module provider/bin/neoclr/CatalogueContract.dll --module "$lib/System.Runtime.dll" \
    --system "$lib/System.runtime.neox" --object-root "$lib/System.Runtime.dll"
