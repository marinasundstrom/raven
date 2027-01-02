"""Exercise the Raven project driver through a neo SDK containing the compiler under test."""
import argparse
import os
from pathlib import Path
import subprocess
import tempfile


def verify(sdk, root):
    neo = sdk / "bin" / ("neo.exe" if os.name == "nt" else "neo")
    def invoke(*args, success=True):
        result = subprocess.run([neo, "--sdk", sdk, *args], cwd=root,
                                capture_output=True, text=True, timeout=180)
        assert (result.returncode == 0) == success, result.stdout + result.stderr
        return result.stdout

    invoke("init", "--name", "Greeting")
    output = root / "bin/neoclr/Greeting.dll"
    source = root / "src/Main.rvn"
    helper = root / "src/Helper.rvn"
    def mark():
        # An emission replaces this file, even if the resulting bytes are identical.
        os.utime(output, (1000000000, 1000000000))
        return output.stat().st_mtime_ns

    invoke("build")
    stamp = mark()
    assert "Hello, Neo!" in invoke("run")
    invoke("build")
    assert output.stat().st_mtime_ns == stamp, "unchanged project emitted again"
    helper.write_text('func Message() -> string => "new helper"\n')
    assert "Hello, Neo!" in invoke("run")
    assert output.stat().st_mtime_ns != stamp, "added source was missed"
    source.write_text('import System.*\nfunc Main() -> int {\n Console.WriteLine(Message())\n return 0\n}\n')
    assert "new helper" in invoke("run")
    old_time = helper.stat().st_mtime_ns
    helper.write_text('func Message() -> string => "new result"\n')
    os.utime(helper, ns=(old_time, old_time))
    assert "new result" in invoke("run"), "same-size preserved-timestamp edit was missed"
    helper.unlink()
    assert "new result" not in invoke("run", success=False), "failed build launched old DLL"
    source.write_text('import System.*\nfunc Main() -> int {\n Console.WriteLine("fixed")\n return 0\n}\n')
    helper.write_text('func Unused() -> int => 0\n')
    invoke("build")
    stamp = mark()
    helper.unlink()
    assert "fixed" in invoke("run")
    assert output.stat().st_mtime_ns != stamp, "removed source was missed"
    output.with_suffix(".deps.json").unlink()
    invoke("build")
    assert output.with_suffix(".deps.json").is_file(), "missing output was not restored"
    # XML projects use the same driver. A parent's managed and private outputs
    # should both track the library that the dependency-first traversal produced.
    (root / "raven.toml").unlink()
    dependency = root / "Library"
    dependency.mkdir()
    def xml(directory, name, kind, source, reference=""):
        (directory / (name + ".rvnproj")).write_text(f"""
<Project Sdk="Microsoft.NET.Sdk">
  <Import Project="$(NeoClrBundleRoot)/lib/NeoCLR.ClassLibrary.props" />
  <PropertyGroup><TargetFramework>net10.0</TargetFramework><OutputType>{kind}</OutputType>
    <EnableDefaultCompileItems>false</EnableDefaultCompileItems></PropertyGroup>
  <ItemGroup><Compile Include="{source}" />{reference}</ItemGroup>
</Project>""")
    xml(dependency, "Library", "Library", "Value.rvn")
    xml(root, "Greeting", "Exe", "src/*.rvn", '<ProjectReference Include="Library/Library.rvnproj" />')
    value = dependency / "Value.rvn"
    value.write_text('module Example { public class Value { static func Get() -> int => 12 } }')
    source.write_text('import System.*\nimport Example.*\nfunc Main() -> int {\n Console.WriteLine(Value.Get())\n return 0\n}\n')
    assert invoke("run").splitlines()[-1] == "12"
    library = dependency / "bin/neoclr/Library.dll"
    stamp = mark()
    os.utime(library, ns=(stamp, stamp))
    invoke("build")
    assert library.stat().st_mtime_ns == stamp and output.stat().st_mtime_ns == stamp
    value.write_text(value.read_text().replace("12", "24"))
    assert invoke("run").splitlines()[-1] == "24"
    assert library.stat().st_mtime_ns != stamp and output.stat().st_mtime_ns != stamp
    staged = output.with_name("Library.dll")
    staged.unlink()
    assert invoke("run").splitlines()[-1] == "24" and staged.is_file()
    value.write_text("invalid Raven source")
    assert "24" not in invoke("run", success=False).splitlines()
    print("Passed unchanged, added, edited, removed, failed and repaired project builds.")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("sdk", type=Path)
    sdk = parser.parse_args().sdk.resolve()
    with tempfile.TemporaryDirectory(prefix="Raven build receipt ") as temp:
        verify(sdk, Path(temp))
