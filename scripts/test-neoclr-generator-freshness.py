"""Verify build reuse when a live generator reads an input outside the project."""
import argparse
import os
from pathlib import Path
import subprocess
import tempfile
from xml.sax.saxutils import escape


def verify(sdk, compiler, root):
    plugin = root / "plugin"
    plugin.mkdir()
    api = escape(str(compiler.parent / "Raven.CodeAnalysis.dll"))
    (plugin / "Discovery.csproj").write_text(f"""
<Project Sdk="Microsoft.NET.Sdk">
  <PropertyGroup><TargetFramework>net10.0</TargetFramework></PropertyGroup>
  <ItemGroup><Reference Include="Raven.CodeAnalysis"><HintPath>{api}</HintPath></Reference></ItemGroup>
</Project>""")
    (plugin / "Discovery.cs").write_text("""
using System;
using Raven.CodeAnalysis;
public sealed class Discovery : ISourceGenerator {
    public void Initialize(GeneratorInitializationContext context) { }
    public void Execute(GeneratorExecutionContext context) {
        var value = Environment.GetEnvironmentVariable("FRESHNESS_VALUE");
        context.AddSource("Generated.rvn", "func Value() -> int => " + value);
        if (Environment.GetEnvironmentVariable("FRESHNESS_ERROR") == "1")
            context.ReportDiagnostic(Diagnostic.Create(DiagnosticDescriptor.Create(
                "TEST001", "Invalid input", "Invalid input", "", "Invalid input", "Test",
                DiagnosticSeverity.Error), Location.None));
    }
}""")
    subprocess.run(["dotnet", "build", plugin, "-o", root / "extensions"], check=True)
    (root / "Example.rvnproj").write_text("""
<Project Sdk="Microsoft.NET.Sdk">
  <Import Project="$(NeoClrBundleRoot)/lib/NeoCLR.ClassLibrary.props" />
  <PropertyGroup><TargetFramework>net10.0</TargetFramework><OutputType>Exe</OutputType>
    <EnableDefaultCompileItems>false</EnableDefaultCompileItems></PropertyGroup>
  <ItemGroup><Compile Include="Main.rvn"/><SourceGenerator Include="extensions/Discovery.dll"/></ItemGroup>
</Project>""")
    (root / "Main.rvn").write_text("import System.*\nfunc Main() { Console.WriteLine(Value()) }\n")
    output = root / "bin/neoclr/Example.dll"
    host = sdk / "bin" / ("neoclr.exe" if os.name == "nt" else "neoclr")

    def launch(value, error=False):
        result = subprocess.run(["dotnet", compiler, "neoclr", "--project", root / "Example.rvnproj",
                                 "--run", host], env=dict(os.environ, NeoClrBundleRoot=str(sdk),
                                 FRESHNESS_VALUE=str(value), FRESHNESS_ERROR=str(int(error))),
                                capture_output=True, text=True, timeout=180)
        if error:
            assert result.returncode and "TEST001" in result.stderr, result
            assert str(value) not in result.stdout.splitlines(), result
        else:
            assert result.returncode == 0 and result.stdout.splitlines()[-1] == str(value), result

    launch(12)
    os.utime(output, (1000000000, 1000000000))
    stamp = output.stat().st_mtime_ns
    launch(12)
    assert output.stat().st_mtime_ns == stamp
    launch(12, error=True)
    launch(24)
    assert output.stat().st_mtime_ns != stamp
    print("Verified unchanged generation, fresh diagnostics and changed generated source.")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("sdk", type=Path)
    parser.add_argument("--compiler", type=Path)
    args = parser.parse_args()
    sdk = args.sdk.resolve()
    with tempfile.TemporaryDirectory() as work:
        verify(sdk, (args.compiler or sdk / "sdk/tools/rvnc/rvnc.dll").resolve(), Path(work))
