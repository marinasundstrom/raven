using System.Reflection;

using Raven.CodeAnalysis.Operations;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.Semantics;

public sealed class EnumImportShadowingTests
{
    [Theory]
    [Trait("Target", "DotNet")]
    [InlineData(false, false)]
    [InlineData(false, true)]
    [InlineData(true, false)]
    [InlineData(true, true)]
    public void DotNet_LexicalValueWinsOverImportedEnumMember(bool parameter, bool bindDiagnosticsFirst)
        => AssertLexicalBinding(parameter, bindDiagnosticsFirst, TargetPlatform.DotNet);

    [Theory]
    [Trait("Target", "NeoCLR")]
    [InlineData(false, false)]
    [InlineData(false, true)]
    [InlineData(true, false)]
    [InlineData(true, true)]
    public void NeoClrCli_LexicalValueWinsOverImportedEnumMember(bool parameter, bool bindDiagnosticsFirst)
        => AssertLexicalBinding(parameter, bindDiagnosticsFirst, TargetPlatform.NeoCLR);

    [Theory]
    [Trait("Target", "DotNet")]
    [InlineData(false, false)]
    [InlineData(false, true)]
    [InlineData(true, false)]
    [InlineData(true, true)]
    public void DotNet_EmittedCodePreservesLexicalValue(bool parameter, bool specificImport)
    {
        var compilation = Create(parameter, TargetPlatform.DotNet, specificImport);
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, TestMetadataReferences.Default);
        var run = loaded.Assembly.GetType("Probe", true)!.GetMethod("Run", BindingFlags.Public | BindingFlags.Static)!;
        Assert.True((bool)run.Invoke(null, null)!);
    }

    private static void AssertLexicalBinding(bool parameter, bool bindDiagnosticsFirst, TargetPlatform target)
    {
        var compilation = Create(parameter, target);
        if (bindDiagnosticsFirst)
            Assert.Empty(compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error));
        var tree = compilation.SyntaxTrees.Single();
        var reference = tree.GetRoot().DescendantNodes().OfType<ReturnStatementSyntax>()
            .Select(statement => statement.Expression).OfType<IdentifierNameSyntax>().Single();
        var symbol = compilation.GetSemanticModel(tree).GetSymbolInfo(reference).Symbol;
        if (parameter)
            Assert.IsAssignableFrom<ParameterSymbol>(symbol);
        else
            Assert.IsAssignableFrom<LocalSymbol>(symbol);
        Assert.Empty(compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error));
        var operation = compilation.GetSemanticModel(tree).GetOperation(reference);
        if (parameter)
            Assert.IsAssignableFrom<ParameterReferenceOperation>(operation);
        else
            Assert.IsAssignableFrom<LocalReferenceOperation>(operation);
    }

    private static Compilation Create(bool parameter, TargetPlatform target, bool specificImport = false)
    {
        var source = """
            import Color.*
            enum Color { Red = 1, Blue = 2 }
            class Probe {
                static func Pick(PARAMETERS) -> Color {
                    LOCAL_DECLARATION
                    return Red
                }
                static func Run() -> bool {
                    return Pick(ARGUMENTS) == Color.Blue
                }
            }
            """
            .Replace("import Color.*", specificImport ? "import Color.Red" : "import Color.*")
            .Replace("PARAMETERS", parameter ? "Red: Color" : "")
            .Replace("LOCAL_DECLARATION", parameter ? "" : "let Red: Color = Color.Blue")
            .Replace("ARGUMENTS", parameter ? "Color.Blue" : "");
        var references = TestMetadataReferences.Default;
        var options = CompilationOptions.DotNet.WithOutputKind(OutputKind.DynamicallyLinkedLibrary);
        if (target == TargetPlatform.NeoCLR)
        {
            var corePath = references.OfType<PortableExecutableReference>()
                .Single(reference => Path.GetFileName(reference.FilePath) == "System.Runtime.dll").FilePath!;
            using var core = Mono.Cecil.AssemblyDefinition.ReadAssembly(corePath);
            core.Name.Name = "NeoCLR.CoreProbe";
            core.Name.PublicKey = [];
            using var image = new MemoryStream();
            core.Write(image);
            references = [.. references, MetadataReference.CreateFromImage(image.ToArray())];
            options = CompilationOptions.NeoCLR.WithOutputKind(OutputKind.DynamicallyLinkedLibrary)
                .WithRuntimeTypeOfContract(null);
        }
        return Compilation.Create("enum_shadowing", [SyntaxTree.ParseText(source)], references, options);
    }
}
