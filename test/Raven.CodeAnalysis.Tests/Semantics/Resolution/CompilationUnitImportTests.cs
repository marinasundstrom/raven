using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

using Xunit;

namespace Raven.CodeAnalysis.Tests.Semantics.Resolution;

[Trait("Target", "Shared")]
public sealed class CompilationUnitImportTests
{
    [Theory]
    [InlineData(false, false)]
    [InlineData(false, true)]
    [InlineData(true, false)]
    [InlineData(true, true)]
    public void LocalAliasOverridesGeneratedPreludeRegardlessOfQueryAndTreeOrder(bool incrementalFirst, bool preludeFirst)
    {
        var prelude = SyntaxTree.ParseText("""
            alias Builder = System.String
            alias Writer = System.IO.StringWriter
            """, path: "App.Prelude.g.rvn");
        var source = SyntaxTree.ParseText("""
            namespace App
            alias Builder = System.Text.StringBuilder

            func Write(builder: Builder, writer: Writer) {}
            """, path: "source.rvn");
        SyntaxTree[] trees = preludeFirst ? [prelude, source] : [source, prelude];
        var compilation = Compilation.Create("Aliases", trees, TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var model = compilation.GetSemanticModel(source);
        var root = source.GetRoot();
        if (incrementalFirst)
            model.GetIncrementalSemanticQueryBinderForTesting(root);
        else
            compilation.GetDiagnostics();

        var function = root.DescendantNodes().OfType<FunctionStatementSyntax>().Single();
        var method = Assert.IsAssignableFrom<MethodSymbol>(model.GetDeclaredSymbol(function));
        Assert.Equal("StringBuilder", method.Parameters[0].Type.UnderlyingSymbol.Name);
        Assert.Equal("StringWriter", method.Parameters[1].Type.UnderlyingSymbol.Name);
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
    }
}
