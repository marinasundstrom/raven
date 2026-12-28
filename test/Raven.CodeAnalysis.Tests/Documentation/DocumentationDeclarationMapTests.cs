using System.Security.Cryptography;
using System.Text;

using Raven.CodeAnalysis.Documentation;
using Raven.CodeAnalysis.Semantics.Tests;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.Documentation;

[Trait("Target", "Shared")]
public sealed class DocumentationDeclarationMapTests : CompilationTestBase, IDisposable
{
    private readonly DirectoryInfo _root = Directory.CreateTempSubdirectory("raven-declarations-");

    private string AssemblyPath => Path.Combine(_root.FullName, "Producer.dll");

    private string MapDirectory => Path.ChangeExtension(AssemblyPath, ".docs");

    [Fact]
    public void ImportedOverloadsResolveToTheirOwnIdentifierLinesAndSourceHash()
    {
        const string source = """
            namespace Links
            // Räven
            public class Box {
                public func Read(value: string) -> int => 1
                public func Read(value: int) -> int => 2
            }
            """;
        var tree = SyntaxTree.ParseText(source, path: Path.Combine(_root.FullName, "Box.rvn"));
        var options = new CompilationOptions(OutputKind.DynamicallyLinkedLibrary);
        var compilation = Compilation.Create("Producer", [tree], TestMetadataReferences.Default, options);
        using var image = new MemoryStream();
        Assert.True(compilation.Emit(image).Success);
        File.WriteAllBytes(AssemblyPath, image.ToArray());
        Directory.CreateDirectory(MapDirectory);
        DocumentationDeclarationMap.Write(compilation, MapDirectory, image.GetBuffer().AsSpan(0, checked((int)image.Length)));
        var map = Assert.IsType<DocumentationDeclarationMap>(DocumentationDeclarationMap.Read(AssemblyPath));

        var reference = MetadataReference.CreateFromFile(AssemblyPath);
        var consumer = Compilation.Create("Consumer", [], [.. TestMetadataReferences.Default, reference], options);
        var box = consumer.GetTypeByMetadataName("Links.Box")!;
        var hash = Convert.ToHexString(SHA256.HashData(Encoding.UTF8.GetBytes(source)));
        void Check(Symbol symbol, int line) =>
            Assert.Equal(new DocumentationDeclarationMap.SourceLine("Box.rvn", hash, line), Assert.Single(map.GetLocations(symbol)));

        Check(box, 3);
        var methods = box.GetMembers("Read").OfType<MethodSymbol>().ToArray();
        Assert.Equal(2, methods.Length);
        Check(methods.Single(m => m.Parameters[0].Type.SpecialType == SpecialType.System_String), 4);
        Check(methods.Single(m => m.Parameters[0].Type.SpecialType == SpecialType.System_Int32), 5);
        Assert.Empty(map.GetLocations(consumer.GetSpecialType(SpecialType.System_String)));
    }

    [Fact]
    public void LocalFunctionsDoNotClaimModuleMemberLocations()
    {
        const string source = """
            namespace Links
            func Compute(value: int) -> int {
                static func AddTwo(n: int) -> int => n + 2
                return AddTwo(value)
            }
            """;
        var tree = SyntaxTree.ParseText(source, path: "Compute.rvn");
        var compilation = Compilation.Create("Producer", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        Assert.DoesNotContain(compilation.GetDiagnostics(), diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);
        var model = compilation.GetSemanticModel(tree);
        var functions = tree.GetRoot().DescendantNodes().OfType<FunctionStatementSyntax>().ToArray();
        Assert.Equal(2, functions.Length);
        File.WriteAllText(AssemblyPath, "image");
        Directory.CreateDirectory(MapDirectory);
        DocumentationDeclarationMap.Write(compilation, MapDirectory, File.ReadAllBytes(AssemblyPath));
        var map = Assert.IsType<DocumentationDeclarationMap>(DocumentationDeclarationMap.Read(AssemblyPath));
        Assert.Equal(2, Assert.Single(map.GetLocations(Assert.IsAssignableFrom<MethodSymbol>(model.GetDeclaredSymbol(functions[0])))).Line);
        Assert.Empty(map.GetLocations(Assert.IsAssignableFrom<MethodSymbol>(model.GetDeclaredSymbol(functions[1]))));
    }

    [Theory]
    [InlineData("{")]
    [InlineData("null")]
    [InlineData("""{"Version":2,"AssemblyHash":"HASH","Symbols":{}}""")]
    [InlineData("""{"Version":1,"AssemblyHash":"old","Symbols":{}}""")]
    [InlineData("""{"Version":1,"AssemblyHash":"HASH","Symbols":{"T:Box":null}}""")]
    [InlineData("""{"Version":1,"AssemblyHash":"HASH","Symbols":{"T:Box":[null]}}""")]
    [InlineData("""{"Version":1,"AssemblyHash":"HASH","Symbols":{"T:Box":[{"Line":3}]}}""")]
    public void InvalidOrStaleOptionalMapIsIgnored(string json)
    {
        File.WriteAllText(AssemblyPath, "image");
        Directory.CreateDirectory(MapDirectory);
        File.WriteAllText(Path.Combine(MapDirectory, "declarations.json"), json.Replace("HASH", DocumentationDeclarationMap.HashText("image")));
        Assert.Null(DocumentationDeclarationMap.Read(AssemblyPath));
    }

    [Fact]
    public void MissingMapOrImageIsIgnored()
    {
        Assert.Null(DocumentationDeclarationMap.Read(AssemblyPath));
        Directory.CreateDirectory(MapDirectory);
        File.WriteAllText(Path.Combine(MapDirectory, "declarations.json"), """{"Version":1,"AssemblyHash":"old","Symbols":{}}""");
        Assert.Null(DocumentationDeclarationMap.Read(AssemblyPath));
    }

    public void Dispose() => _root.Delete(recursive: true);
}
