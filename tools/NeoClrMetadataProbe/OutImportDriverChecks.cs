using System.Diagnostics;

using NeoCLR.Metadata.Experimental.Model;

namespace NeoClrMetadataProbe;

internal static class OutImportDriverChecks
{
    internal static async Task Run(string driver, string root, string output)
    {
        driver = Path.GetFullPath(driver);
        root = Path.GetFullPath(root);
        output = Path.GetFullPath(output);
        if (Directory.Exists(output)) throw new IOException("output must be fresh");
        Directory.CreateDirectory(output);
        var library = Path.Combine(output, "RavenOut.dll");
        foreach (var name in new[] { "Library", "Consumer" })
        {
            var path = name == "Library" ? library : Path.Combine(output, "RavenOutConsumer.dll");
            var start = new ProcessStartInfo("dotnet") { WorkingDirectory = root, RedirectStandardOutput = true, RedirectStandardError = true };
            foreach (var argument in new[] { driver, "neoclr", "--extended-cli", "--library", "--core-reference", Path.Combine(root, "api-docs/reference/NeoCLR.CoreProbe.dll"), "-o", path, Path.Combine(root, "samples/metadata-forwarding/out-parameters", name + ".rvn") })
                start.ArgumentList.Add(argument);
            if (name == "Consumer")
            {
                start.ArgumentList.Add("--reference");
                start.ArgumentList.Add(library);
            }
            using var process = Process.Start(start)!;
            var stdout = process.StandardOutput.ReadToEndAsync();
            var stderr = process.StandardError.ReadToEndAsync();
            await process.WaitForExitAsync();
            var diagnostics = await stdout + await stderr;
            if (process.ExitCode != 0) throw new Exception(diagnostics);
            var snapshot = AssemblyDefinition.ReadExtendedCliAssembly(File.ReadAllBytes(path));
            if (name == "Library")
            {
                foreach (var method in new[] { "Fill", "Forward", "Copy", "Read" })
                {
                    var definition = snapshot.MainModule.Functions.Single(m => m.Name == method);
                    if (!definition.TryGetSignature(out var signature) || signature!.ParameterTypes[0].ByReferenceElement is null ||
                        signature.OutParameters.Contains(0) != (method != "Read"))
                        throw new Exception("ref/out contract lost: " + method);
                }
            }
            else if (snapshot.MainModule.MemberReferences.Count != 2 || snapshot.MainModule.MemberReferences.Any(m => m.Namespace != "Example"))
                throw new Exception("module-level import scope lost");
        }
        Console.WriteLine("PASS artifact-only ref/out module-function imports and generic output signatures");
    }
}
