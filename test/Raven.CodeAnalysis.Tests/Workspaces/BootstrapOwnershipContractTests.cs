using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.Workspaces;

[Trait("Target", "NeoCLR")]
public sealed class BootstrapOwnershipContractTests
{
    private static BootstrapOwnershipManifest Read(string json)
    {
        var path = Path.GetTempFileName();
        try
        {
            File.WriteAllText(path, json);
            return BootstrapOwnershipManifest.Read(path);
        }
        finally
        {
            File.Delete(path);
        }
    }

    [Theory]
    [InlineData("null")]
    [InlineData("{")]
    [InlineData("""{"version":1,"libraries":[null]}""")]
    [InlineData("""{"version":1,"libraries":[]}""")]
    [InlineData("""{"version":1,"libraries":[{"assemblyName":"A","sources":null,"types":["C"]}]}""")]
    [InlineData("""{"version":1,"libraries":[{"assemblyName":"A","sources":["C.rvn"],"types":["C","C"]}]}""")]
    public void InvalidCatalogHasControlledFailure(string json)
        => Assert.Throws<InvalidDataException>(() => Read(json));

    [Theory]
    [InlineData("\"disposal\":{\"assemblyName\":\"Library\"}")]
    [InlineData("\"disposal\":{\"assemblyName\":\"Library\",\"interfaceTypeName\":null}")]
    [InlineData("\"iteration\":{\"assemblyName\":\"Library\",\"iteratorTypeName\":\"C\"}")]
    [InlineData("\"failure\":{\"assemblyName\":\"Other\",\"namespaceName\":\"N\",\"functionName\":\"Fail\"}")]
    [InlineData("\"unknown\":true")]
    public void InvalidContractHasControlledFailure(string contract)
        => Assert.Throws<InvalidDataException>(() => Read($$$"""
            {"version":1,"libraries":[{"assemblyName":"Library","sources":["C.rvn"],"types":["C"]}],{{{contract}}}}
            """));

    [Fact]
    public void PrimitiveProvidersDistinguishSourceAndImportedDeclarations()
    {
        var manifest = Read("""
            {"Version":1,"Libraries":[
                {"AssemblyName":"Numbers","Sources":["N.rvn"],"Types":["System.Int32"]},
                {"AssemblyName":"Text","Sources":["T.rvn"],"Types":["System.Character"]}],
             "NativePrimitives":{"System.Int32":"Numbers","System.Character":"Text"}}
            """);
        var metadata = manifest.Apply(CompilationOptions.NeoCLR, "Text", "Core").MetadataImportOptions!;
        Assert.Equal("Numbers", metadata.PrimitiveAssemblies[SpecialType.System_Int32]);
        Assert.Equal(SpecialType.System_Char, Assert.Single(metadata.SourcePrimitiveTypes));
        Assert.False(metadata.PrimitiveAssemblies.ContainsKey(SpecialType.System_Char));
    }

    [Theory]
    [InlineData("Library", "C", true)]
    [InlineData("Other", "C", false)]
    [InlineData("Library", "Missing", false)]
    public void SourceOwnerMustMatchCompilation(string assembly, string name, bool valid)
    {
        var manifest = Read($$$"""
            {"version":1,"libraries":[{"assemblyName":"Library","sources":["C.rvn"],"types":["{{{name}}}"]}]}
            """);
        var compilation = Compilation.Create(assembly, [SyntaxTree.ParseText("public class C {}")],
            TargetFrameworkResolver.GetReferenceAssemblies(TargetFrameworkResolver.ResolveVersion("net11.0"))
                .Select(MetadataReference.CreateFromFile).ToArray(),
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        if (valid)
            manifest.Validate(compilation);
        else
            Assert.Throws<InvalidDataException>(() => manifest.Validate(compilation));
    }
}
