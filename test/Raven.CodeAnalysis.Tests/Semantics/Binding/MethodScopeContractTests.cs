using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public sealed class MethodScopeContractTests
{
    [Fact]
    public void ParameterNamesAndDeclarationsRefreshTogetherWhenTheSignatureChanges()
    {
        var (binder, method, parameter) = Create();
        Assert.Same(Assert.Single(method.TypeParameters), binder.LookupType("T"));
        Assert.Equal(0, binder.ScopeStateBuildCountForTesting);

        var original = Assert.Single(method.Parameters);
        Assert.Same(original, binder.LookupSymbol("item"));
        Assert.Same(original, binder.BindDeclaredSymbol(parameter));
        Assert.Equal(1, binder.ScopeStateBuildCountForTesting);

        var replacement = new SourceParameterSymbol("changed", original.Type, method, method.ContainingType,
            method.ContainingNamespace, [parameter.GetLocation()], [parameter.GetReference()]);
        method.SetParameters([replacement]);
        Assert.Same(replacement, binder.BindDeclaredSymbol(parameter));
        Assert.Same(replacement, binder.LookupSymbol("changed"));
        Assert.Null(binder.LookupSymbol("item"));
        Assert.Equal(2, binder.ScopeStateBuildCountForTesting);
    }

    [Fact]
    public void ParallelReadersShareOneCompletedScope()
    {
        var (binder, method, parameter) = Create();
        var expected = Assert.Single(method.Parameters);
        Parallel.For(0, 32, i =>
        {
            var actual = i % 2 == 0 ? binder.LookupSymbol("item") : binder.BindDeclaredSymbol(parameter);
            Assert.Same(expected, actual);
        });
        Assert.Equal(1, binder.ScopeStateBuildCountForTesting);
    }

    [Theory]
    [InlineData("_", false)]
    [InlineData("hidden", true)]
    public void UnnamedParametersAreBoundOnlyByDeclaration(string name, bool implicitName)
    {
        var (binder, method, parameter) = Create();
        var symbol = new SourceParameterSymbol(name, Assert.Single(method.Parameters).Type, method, method.ContainingType,
            method.ContainingNamespace, [parameter.GetLocation()], [parameter.GetReference()], hasImplicitName: implicitName);
        method.SetParameters([symbol]);
        Assert.Null(binder.LookupSymbol(name));
        Assert.Same(symbol, binder.BindDeclaredSymbol(parameter));

        var otherTree = SyntaxTree.ParseText(Source);
        var other = otherTree.GetRoot().DescendantNodes().OfType<ParameterSyntax>().Single();
        Assert.Equal(parameter.Span, other.Span);
        Assert.Null(binder.BindDeclaredSymbol(other));
    }

    private const string Source = "class Container { func Read<T>(item: T) -> T => item }";

    private static (MethodBinder Binder, SourceMethodSymbol Method, ParameterSyntax Parameter) Create()
    {
        var tree = SyntaxTree.ParseText(Source);
        var compilation = Compilation.Create("MethodScope", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        var model = compilation.GetSemanticModel(tree);
        var declaration = tree.GetRoot().DescendantNodes().OfType<MethodDeclarationSyntax>().Single();
        var method = Assert.IsType<SourceMethodSymbol>(model.GetDeclaredSymbol(declaration));
        var parent = new CompilationUnitBinder(new GlobalBinder(compilation), model);
        return (new MethodBinder(method, parent), method, declaration.ParameterList.Parameters.Single());
    }
}
