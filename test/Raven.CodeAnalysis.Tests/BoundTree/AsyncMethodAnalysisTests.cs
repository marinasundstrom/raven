using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class AsyncMethodAnalysisTests
{
    private readonly NamedTypeSymbol _type = Named("Core", "Example.Value");
    private readonly Symbol _owner = Make<Symbol>(SymbolKind.Namespace, "Root");

    [Theory]
    [InlineData(false, false, false, false)]
    [InlineData(false, true, false, true)]
    [InlineData(true, false, false, true)]
    [InlineData(true, true, false, true)]
    [InlineData(false, true, true, false)]
    [InlineData(true, false, true, false)]
    [InlineData(true, true, true, false)]
    [InlineData(false, false, true, false)]
    public void MethodsAndLambdasFollowTheSamePolicy(bool awaits, bool heap, bool runtime, bool requiresMachine)
    {
        var services = Services(heap, runtime);
        var method = Method();
        var lambda = new SourceLambdaSymbol([], _type, method, isAsync: true);
        var body = awaits ? AwaitBody() : new BoundBlockStatement([]);
        var expected = new AsyncMethodAnalysis(requiresMachine, awaits);
        Assert.Equal(expected, AsyncMethodAnalysis.Analyze(services, method, body));
        Assert.Equal(expected, AsyncMethodAnalysis.Analyze(services, lambda, body));
        Assert.Equal(awaits, method.ContainsAwait);
        Assert.Equal(awaits, lambda.ContainsAwait);
    }

    [Fact]
    public void SynchronousBodiesIgnoreHeapPolicy()
    {
        var services = Services(heap: true);
        var method = Method(isAsync: false);
        var lambda = new SourceLambdaSymbol([], _type, method);
        var body = new BoundBlockStatement([]);
        Assert.Equal(default, AsyncMethodAnalysis.Analyze(services, method, body));
        Assert.Equal(default, AsyncMethodAnalysis.Analyze(services, lambda, body));
    }

    [Fact]
    public void MethodRetainsBindingEvidenceButLambdaUsesItsCurrentBody()
    {
        var services = Services();
        var method = Method();
        var lambda = new SourceLambdaSymbol([], _type, method, isAsync: true);
        method.SetContainsAwait(true);
        lambda.SetContainsAwait(true);
        var body = new BoundBlockStatement([]);
        Assert.True(AsyncMethodAnalysis.Analyze(services, method, body).ContainsAwait);
        Assert.False(AsyncMethodAnalysis.Analyze(services, lambda, body).ContainsAwait);
        Assert.False(lambda.ContainsAwait);
    }

    [Theory]
    [InlineData("async func F() { await Work() }", true)]
    [InlineData("async func F() => await Work()", true)]
    [InlineData("class C { async func F() { await Work() } }", true)]
    [InlineData("class C { async func F() => await Work() }", true)]
    [InlineData("async func F() { async func G() { await Work() } }", false)]
    public void DeclarationFallbackExcludesNestedFunctions(string source, bool awaits)
    {
        var declaration = SyntaxTree.ParseText(source).GetRoot().DescendantNodes()
            .First(n => n is FunctionStatementSyntax or MethodDeclarationSyntax);
        var method = Method(declaration.GetReference());
        var result = AsyncMethodAnalysis.Analyze(Services(), method, new BoundBlockStatement([]));
        Assert.Equal(new AsyncMethodAnalysis(awaits, awaits), result);
        Assert.Equal(awaits, method.ContainsAwait);
    }

    private SourceMethodSymbol Method(SyntaxReference? declaration = null, bool isAsync = true) =>
        new("F", _type, [], _owner, null, null, [], declaration is null ? [] : [declaration], isAsync: isAsync);

    private BoundBlockStatement AwaitBody() =>
        new([new BoundExpressionStatement(new BoundAwaitExpression(new BoundDefaultValueExpression(_type), _type, _type,
            Make<MethodSymbol>(SymbolKind.Method, "GetAwaiter"), Make<MethodSymbol>(SymbolKind.Method, "GetResult"),
            Make<PropertySymbol>(SymbolKind.Property, "IsCompleted")))]);

    private static StateMachineServices Services(bool heap = false, bool runtime = false)
    {
        var services = Make<StateMachineServices>(SymbolKind.Namespace, "Services");
        Set(services, "get_UseHeapAsyncStateMachines", heap);
        Set(services, "get_IsRuntimeAsyncEnabled", runtime);
        return services;
    }
}
