using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

public sealed class RecordCopyParameterTests
{
    [Theory]
    [Trait("Target", "Shared")]
    [InlineData("record Data(Value: int)", "original")]
    [InlineData("open record Data(Value: int)", "original")]
    [InlineData("record struct Data(Value: int)", "other")]
    [InlineData("record Data { init(snapshot: Data) {} }", "snapshot")]
    public void CopyParameterPreservesTheDeclaredOrSynthesizedName(string source, string expected)
    {
        var compilation = Create(source);
        var type = compilation.GetTypeByMetadataName("Data")!;
        var copy = Assert.Single(type.InstanceConstructors, constructor => constructor.Parameters.Length == 1 &&
            SymbolEqualityComparer.Default.Equals(constructor.Parameters[0].Type, type));
        Assert.Equal(expected, copy.Parameters[0].Name);
    }

    [Fact]
    [Trait("Target", "DotNet")]
    public void DotNet_DerivedCSharpRecordCanNameTheCopyArgument()
    {
        var compilation = Create("public open record Data(Value: int)");
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));

        var tree = Microsoft.CodeAnalysis.CSharp.CSharpSyntaxTree.ParseText("""
            public sealed record Derived : Data {
                public Derived(Data value) : base(original: value) {}
            }
            """);
        var paths = TargetFrameworkResolver.GetReferenceAssemblies(TargetFrameworkResolver.ResolveVersion("net11.0"));
        var client = Microsoft.CodeAnalysis.CSharp.CSharpCompilation.Create("CopyClient", [tree],
            paths.Select(path => Microsoft.CodeAnalysis.MetadataReference.CreateFromFile(path))
                .Append(Microsoft.CodeAnalysis.MetadataReference.CreateFromImage(image.ToArray())),
            new Microsoft.CodeAnalysis.CSharp.CSharpCompilationOptions(Microsoft.CodeAnalysis.OutputKind.DynamicallyLinkedLibrary));
        using var output = new MemoryStream();
        var consumed = client.Emit(output);
        Assert.True(consumed.Success, string.Join(Environment.NewLine, consumed.Diagnostics));
    }

    private static Compilation Create(string source)
    {
        var compilation = Compilation.Create("CopyLibrary", [SyntaxTree.ParseText(source)], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        Assert.DoesNotContain(compilation.GetDiagnostics(), diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);
        return compilation;
    }
}
