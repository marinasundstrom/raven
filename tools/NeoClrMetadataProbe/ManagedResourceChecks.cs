using NeoCLR.Metadata.Experimental.Model;

using Raven.CodeAnalysis;
using Raven.CodeAnalysis.NeoClr;

namespace NeoClrMetadataProbe;

internal static class ManagedResourceChecks
{
    internal static void Run()
    {
        var identity = new AssemblyIdentity("ResourceRejection", new Version(1, 0, 0, 0));
        var configuration = new NeoClrEmitOptions(identity, identity, []);
        var compilation = Compilation.Create("ResourceRejection", [], []);
        foreach (var binary in new[] { false, true })
        {
            var backend = new NeoClrEmissionBackend(configuration, binary);
            var options = new EmitOptions().WithBackend(backend).WithManifestResources([
                new ResourceDescription("catalog.json", () => throw new InvalidOperationException("Native rejection must not open resource streams."), true)]);
            var projectOptions = new EmitOptions().WithBackend(backend).WithManifestResources([
                new ProjectResourceInfo(Path.Combine(Path.GetTempPath(), Guid.NewGuid().ToString("N")), "project.json").ToResourceDescription()]);
            foreach (var resourceOptions in new[] { options, projectOptions })
            {
                using var output = new MemoryStream();
                output.WriteByte(17);
                var result = backend.Emit(compilation, output, null, resourceOptions);
                if (result.Success || !result.Diagnostics.Any(d => d.Id == "NEOMETA002" && d.GetMessage().Contains("resource")) ||
                    !output.ToArray().SequenceEqual(new byte[] { 17 }) || output.Position != 1)
                    throw new InvalidOperationException("Native resource capability rejection failed.");
            }
        }
        Console.WriteLine("PASS: native binary and JSON resource rejection preserves output and provider laziness.");
    }
}
