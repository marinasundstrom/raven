#!/usr/bin/env bash
set -euo pipefail

ROOT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
RAVEN_COMPILER_PROJECT="$ROOT_DIR/src/Raven.Compiler/Raven.Compiler.csproj"

assert_file_exists() {
  local file_path="$1"
  if [[ ! -f "$file_path" ]]; then
    echo "Missing expected file: $file_path" >&2
    exit 1
  fi
}

read_project_target_framework() {
  local project_file="$1"
  local tfm
  tfm="$(sed -nE 's|.*<TargetFramework>[[:space:]]*([^<[:space:]]+)[[:space:]]*</TargetFramework>.*|\1|p' "$project_file" | head -n1)"
  if [[ -z "$tfm" ]]; then
    echo "Could not read TargetFramework from '$project_file'." >&2
    exit 1
  fi

  echo "$tfm"
}

dotnet build "$RAVEN_COMPILER_PROJECT" -f net11.0 \
  /property:UseRavenCoreReference=false /property:WarningLevel=0
RAVEN_SAMPLE_TOOLCHAIN=repository bash "$ROOT_DIR/scripts/build-project-samples.sh" \
  --configuration Debug --rvn-only aspnet-minimal-api efcore-expression-trees

aspnet_project="$ROOT_DIR/samples/projects/aspnet-minimal-api/AspNetMinimalApi.rvnproj"
aspnet_tfm="$(read_project_target_framework "$aspnet_project")"
aspnet_output_dir="$ROOT_DIR/samples/projects/aspnet-minimal-api/bin/Debug/$aspnet_tfm"
assert_file_exists "$aspnet_output_dir/AspNetMinimalApi.dll"
assert_file_exists "$aspnet_output_dir/AspNetMinimalApi.pdb"
assert_file_exists "$aspnet_output_dir/AspNetMinimalApi.runtimeconfig.json"
# Web projects resolve ASP.NET Core through the shared framework.
grep -Fq '"Microsoft.AspNetCore.App"' "$aspnet_output_dir/AspNetMinimalApi.runtimeconfig.json"

efcore_project="$ROOT_DIR/samples/projects/efcore-expression-trees/EfCoreExpressionTrees.rvnproj"
efcore_tfm="$(read_project_target_framework "$efcore_project")"
efcore_output_dir="$ROOT_DIR/samples/projects/efcore-expression-trees/bin/Debug/$efcore_tfm"
assert_file_exists "$efcore_output_dir/EfCoreExpressionTrees.dll"
assert_file_exists "$efcore_output_dir/EfCoreExpressionTrees.pdb"
assert_file_exists "$efcore_output_dir/EfCoreExpressionTrees.runtimeconfig.json"
assert_file_exists "$efcore_output_dir/Microsoft.EntityFrameworkCore.dll"
assert_file_exists "$efcore_output_dir/Microsoft.EntityFrameworkCore.InMemory.dll"

echo "Debug sample smoke checks passed."

echo
echo "Running debug breakpoint binding checks..."
bash "$ROOT_DIR/scripts/test-debug-breakpoint-bindings.sh"
