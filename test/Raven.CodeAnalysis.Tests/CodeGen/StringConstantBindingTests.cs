using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.CodeGen;

public sealed class StringConstantBindingTests
{
    private static Compilation Create(TargetPlatform target)
    {
        var tree = SyntaxTree.ParseText("""
            static class Names {
                const TypeName: string = "Optional"
                const Qualified: string = "System." + TypeName
            }
            static class Imports {
                const Text: string = "import ${Names.Qualified}.*"
            }
            """);
        return Compilation.Create("ConstantStrings", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary).WithTargetPlatform(target));
    }

    [Fact, Trait("Target", "DotNet")]
    public void DotNetEmitsInterpolatedConstantAsLiteral()
    {
        var compilation = Create(TargetPlatform.DotNet);
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        var field = loaded.Assembly.GetType("Imports")!.GetField("Text")!;
        Assert.Equal("import System.Optional.*", field.GetRawConstantValue());
    }

    [Fact, Trait("Target", "NeoCLR")]
    public void NeoClrBindsInterpolatedConstantWithHostReferences()
    {
        var compilation = Create(TargetPlatform.NeoCLR);
        var model = compilation.GetSemanticModel(compilation.SyntaxTrees.Single());
        Assert.DoesNotContain(model.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        var field = compilation.GetTypeByMetadataName("Imports")!.GetMembers("Text").OfType<FieldSymbol>().Single();
        Assert.Equal("import System.Optional.*", field.GetConstantValue());
    }

    [Theory, Trait("Target", "Shared")]
    [InlineData("\"prefix\" + GetText()")]
    [InlineData("\"prefix${GetText()}\"")]
    [InlineData("System.String.Concat(\"prefix\", \"suffix\")")]
    public void CallsAreNotStringConstants(string expression)
    {
        var tree = SyntaxTree.ParseText($$"""
            static class Names {
                static func GetText() -> string => "suffix"
                const Text: string = {{expression}}
            }
            """);
        var compilation = Compilation.Create("NonConstant", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        Assert.Contains(compilation.GetDiagnostics(), d => d.Id == "RAV0171");
    }
}
