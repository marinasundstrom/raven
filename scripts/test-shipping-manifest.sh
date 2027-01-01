#!/usr/bin/env bash
set -euo pipefail

: "${NeoClrBundleRoot:?Set NeoClrBundleRoot to the preview.25 native bundle}"
: "${RVNC:?Set RVNC to the native-enabled rvnc.dll under test}"
repo=$(cd "$(dirname "$0")/.." && pwd)
scratch=$(mktemp -d)
trap 'rm -rf "$scratch"' EXIT

for project in raven.toml Shipping.rvnproj; do
    directory="$scratch/$project-project"
    mkdir "$directory"
    cp "$repo/test/fixtures/project-system/shipping/"{Main.rvn,"$project"} "$directory"
    output=$(dotnet "$RVNC" neoclr --project "$directory/$project" --run "$NeoClrBundleRoot/bin/neoclr")
    grep -Fxq '201' <<< "$output"
    echo "$project returned HTTP status 201 on neoCLR"

    sed 's/0.1.0-preview.25/0.1.0-unavailable/' "$directory/$project" > "$directory/invalid"
    mv "$directory/invalid" "$directory/$project"
    if dotnet "$RVNC" neoclr --project "$directory/$project" > "$directory/diagnostic" 2>&1; then
        echo "Unexpectedly resolved unavailable Neo.Web version" >&2
        exit 1
    fi
    grep -Fq "Package 'Neo.Web' version '0.1.0-unavailable' is unavailable" "$directory/diagnostic"
done
