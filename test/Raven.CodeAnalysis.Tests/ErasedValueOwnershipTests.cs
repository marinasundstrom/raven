namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "NeoCLR")]
public sealed class ErasedValueOwnershipTests
{
    [Theory]
    [InlineData("System.Runtime.Value", "Library", true)]
    [InlineData("System.Runtime.Value", "Other", false)]
    [InlineData("System.Value", "Library", false)]
    [InlineData("Application.Value", "Library", false)]
    public void CarrierOwnerMustBeDeclaredAndIsNotACliSpecialType(string typeName, string owner, bool valid)
    {
        var path = Path.GetTempFileName();
        try
        {
            File.WriteAllText(path, $$$"""
                {"version":1,"libraries":[{"assemblyName":"Library","sources":["Value.rvn"],"types":["{{{typeName}}}"]}],
                 "nativePrimitives":{"{{{typeName}}}":"{{{owner}}}"}}
                """);
            if (!valid)
            {
                Assert.Throws<InvalidDataException>(() => BootstrapOwnershipManifest.Read(path));
                return;
            }
            var manifest = BootstrapOwnershipManifest.Read(path);
            foreach (var output in new[] { "Library", "Consumer" })
            {
                var options = manifest.Apply(CompilationOptions.NeoCLR, output, "Core");
                Assert.Empty(options.MetadataImportOptions!.PrimitiveAssemblies);
                Assert.Empty(options.MetadataImportOptions.SourcePrimitiveTypes);
            }
            Assert.Throws<InvalidDataException>(() => manifest.Apply(new CompilationOptions(OutputKind.DynamicallyLinkedLibrary), "Library", "Core"));
        }
        finally { File.Delete(path); }
    }
}
