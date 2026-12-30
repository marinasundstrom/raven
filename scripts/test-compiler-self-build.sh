#!/usr/bin/env bash
set -euo pipefail

cd "$(dirname "$0")/.."
case "${1:-}" in
  "") scripts/test-compiler-parity.sh ;;
  --no-build) ;; # Reuse first-generation parity outputs from this checkout.
  *) echo "Usage: $0 [--no-build]" >&2; exit 2 ;;
esac

project=src/Raven.CodeAnalysis.Raven/Raven.CodeAnalysis.Raven.rvnproj
tests="$PWD/test/CompilerParity/Raven/bin/Debug/net11.0"
library=Raven.CodeAnalysis.Raven.dll
if [[ ! -f "$tests/$library" || ! -f "$tests/Raven.CompilerParity.Raven.Tests.dll" ]]; then
  echo "Run scripts/test-compiler-parity.sh first." >&2
  exit 1
fi

mkdir -p artifacts/compiler-parity
run=$(mktemp -d "$PWD/artifacts/compiler-parity/self-build.XXXXXXXX")
echo "Self-build results in $run"
git rev-parse HEAD > "$run/revision"
git status --short > "$run/worktree"
dotnet --version > "$run/sdk"
# Resolve the same inputs as CoreCompile without running the C# compiler again.
dotnet msbuild "$project" -m:1 -p:WarningLevel=0 \
  -t:'ResolveReferences;IncludePortSyntaxTree;IncludePortDiagnostics;GeneratePortBoundTree;IncludePortSymbolVisitors;IncludePortSymbolNodes' \
  -getProperty:DefineConstants,AssemblyName -getItem:Compile,ReferencePath,EmbeddedResource > "$run/inputs.json"

dotnet build test/CompilerParity/Bootstrap/Raven.CompilerBootstrap.csproj \
  -p:WarningLevel=0 "-p:BootstrapCompilerDirectory=$tests" -o "$run/host"
cmp "$tests/$library" "$run/host/$library"
dotnet "$run/host/Raven.CompilerBootstrap.dll" "$run/inputs.json" "$run/$library"
shasum -a 256 "$tests/$library" "$run/$library" > "$run/assemblies.sha256"

# The tests need the aliased C# assembly for differential checks. Only the
# test process loads it. Keep the original test output and compiler intact.
mkdir "$run/tests"
cp -R "$tests/." "$run/tests/"
rm -f "$run/tests/Raven.CodeAnalysis.Raven.pdb"
cp "$run/$library" "$run/tests/$library"
dotnet vstest "$run/tests/Raven.CompilerParity.Raven.Tests.dll" \
  --logger:'console;verbosity=normal' --logger:'trx;LogFileName=results.trx' --ResultsDirectory:"$run"
