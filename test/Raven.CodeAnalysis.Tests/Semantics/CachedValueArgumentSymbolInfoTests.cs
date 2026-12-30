using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

public sealed class CachedValueArgumentSymbolInfoTests
{
    [Theory]
    [Trait("Target", "DotNet")]
    [InlineData(false)]
    [InlineData(true)]
    public void DotNetGuardCaptureQueriesReuseCanonicalBoundSymbol(bool diagnosticsFirst)
        => AssertCachedGuard(diagnosticsFirst, TargetPlatform.DotNet);

    [Theory]
    [Trait("Target", "NeoCLR")]
    [InlineData(false)]
    [InlineData(true)]
    public void NeoClrGuardCaptureQueriesReuseCanonicalBoundSymbol(bool diagnosticsFirst)
        => AssertCachedGuard(diagnosticsFirst, TargetPlatform.NeoCLR);

    private static void AssertCachedGuard(bool diagnosticsFirst, TargetPlatform target)
    {
        var instrumentation = new PerformanceInstrumentation();
        var tree = SyntaxTree.ParseText(Source);
        var compilation = Compilation.Create("CachedGuard", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary, performanceInstrumentation: instrumentation).WithTargetPlatform(target));
        var model = compilation.GetSemanticModel(tree);
        if (diagnosticsFirst)
            Assert.DoesNotContain(model.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        var argument = tree.GetRoot().DescendantNodes().OfType<IdentifierNameSyntax>()
            .Single(n => n.Identifier.ValueText == "count" && n.Parent is ArgumentSyntax);
        var symbol = Assert.IsAssignableFrom<LocalSymbol>(model.GetSymbolInfo(argument).Symbol);
        var designation = tree.GetRoot().DescendantNodes().OfType<SingleVariableDesignationSyntax>()
            .Single(n => n.Identifier.ValueText == "count");
        Assert.Same(symbol, model.GetDeclaredSymbol(designation));
        var before = instrumentation.SemanticQuery.CaptureSnapshot();
        for (var i = 0; i < 3; i++)
            Assert.Same(symbol, model.GetSymbolInfo(argument).Symbol);
        var delta = SemanticQueryInstrumentation.Subtract(instrumentation.SemanticQuery.CaptureSnapshot(), before);
        Assert.Equal(3, delta.SymbolInfoBoundCacheHits + delta.SymbolInfoCacheHits);
        Assert.DoesNotContain(model.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
    }

    [Theory]
    [Trait("Target", "DotNet")]
    [InlineData(false, false)]
    [InlineData(false, true)]
    [InlineData(true, false)]
    [InlineData(true, true)]
    public void DotNetGuardCaptureDoesNotLeakIntoItsFailureBranch(bool diagnosticsFirst, bool querySuccessFirst)
        => AssertFailureScope(diagnosticsFirst, querySuccessFirst, TargetPlatform.DotNet);

    [Theory]
    [Trait("Target", "NeoCLR")]
    [InlineData(false, false)]
    [InlineData(false, true)]
    [InlineData(true, false)]
    [InlineData(true, true)]
    public void NeoClrGuardCaptureDoesNotLeakIntoItsFailureBranch(bool diagnosticsFirst, bool querySuccessFirst)
        => AssertFailureScope(diagnosticsFirst, querySuccessFirst, TargetPlatform.NeoCLR);

    private static void AssertFailureScope(bool diagnosticsFirst, bool querySuccessFirst, TargetPlatform target)
    {
        var tree = SyntaxTree.ParseText(Source.Replace("else { return }", "else { Consume(count); return }"));
        var compilation = Compilation.Create("GuardFailureScope", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary).WithTargetPlatform(target));
        var model = compilation.GetSemanticModel(tree);
        if (diagnosticsFirst)
            _ = model.GetDiagnostics();
        var arguments = tree.GetRoot().DescendantNodes().OfType<IdentifierNameSyntax>()
            .Where(n => n.Identifier.ValueText == "count" && n.Parent is ArgumentSyntax).ToArray();
        if (querySuccessFirst)
            Assert.IsAssignableFrom<LocalSymbol>(model.GetSymbolInfo(arguments[1]).Symbol);
        Assert.False(model.GetSymbolInfo(arguments[0]).Symbol is LocalSymbol);
        Assert.IsAssignableFrom<LocalSymbol>(model.GetSymbolInfo(arguments[1]).Symbol);
        Assert.False(model.GetSymbolInfo(arguments[0]).Symbol is LocalSymbol);
        Assert.Contains(model.GetDiagnostics(), d => d.Id == "RAV0103" && d.Location.SourceSpan == arguments[0].Span);
    }

    [Theory]
    [Trait("Target", "DotNet")]
    [InlineData(false, false)]
    [InlineData(false, true)]
    [InlineData(true, false)]
    [InlineData(true, true)]
    public void DotNetFailureBranchResolvesExistingField(bool diagnosticsFirst, bool querySuccessFirst)
        => AssertExistingField(diagnosticsFirst, querySuccessFirst, TargetPlatform.DotNet);

    [Theory]
    [Trait("Target", "NeoCLR")]
    [InlineData(false, false)]
    [InlineData(false, true)]
    [InlineData(true, false)]
    [InlineData(true, true)]
    public void NeoClrFailureBranchResolvesExistingField(bool diagnosticsFirst, bool querySuccessFirst)
        => AssertExistingField(diagnosticsFirst, querySuccessFirst, TargetPlatform.NeoCLR);

    private static void AssertExistingField(bool diagnosticsFirst, bool querySuccessFirst, TargetPlatform target)
    {
        var source = Source.Replace("class Probe {", "class Probe {\n    static field count: int = 7\n")
            .Replace("else { return }", "else { Consume(count); return }");
        var tree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create("GuardExistingField", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary).WithTargetPlatform(target));
        var model = compilation.GetSemanticModel(tree);
        if (diagnosticsFirst)
            Assert.DoesNotContain(model.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        var arguments = tree.GetRoot().DescendantNodes().OfType<IdentifierNameSyntax>()
            .Where(n => n.Identifier.ValueText == "count" && n.Parent is ArgumentSyntax).ToArray();
        if (querySuccessFirst)
            Assert.IsAssignableFrom<LocalSymbol>(model.GetSymbolInfo(arguments[1]).Symbol);
        var field = Assert.IsAssignableFrom<FieldSymbol>(model.GetSymbolInfo(arguments[0]).Symbol);
        Assert.IsAssignableFrom<LocalSymbol>(model.GetSymbolInfo(arguments[1]).Symbol);
        Assert.Same(field, model.GetSymbolInfo(arguments[0]).Symbol);
        Assert.DoesNotContain(model.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
    }

    private const string Source = """
        class Probe {
            static func Consume(count: int) -> unit {}

            static func Run(value: object?) -> unit {
                let count: int = value else { return }
                Consume(count)
            }
        }
        """;
}
