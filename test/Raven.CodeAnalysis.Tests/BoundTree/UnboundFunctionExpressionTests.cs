using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class UnboundFunctionExpressionTests
{
    [Theory]
    [InlineData("x => x", "x")]
    [InlineData("() => 1", "")]
    [InlineData("(left, right) => left", "left,right")]
    public void ReplayKeepsInitialParametersInSourceOrder(string source, string names)
    {
        var syntax = Parse(source);
        var parameters = BoundUnboundFunctionExpression.GetParameterSyntaxes(syntax);
        Assert.Equal(names, string.Join(",", parameters.Select(p => p.Identifier.Text)));
        var symbols = parameters.Select(p => Make<ParameterSymbol>(SymbolKind.Parameter, p.Identifier.Text)).ToArray();
        var lambda = new SourceLambdaSymbol(symbols, Named("Core", "Result"), Named("App", "Owner"));
        var original = lambda.Parameters;
        var replay = new BoundUnboundFunctionExpression(lambda, syntax, parameters, default, default);
        lambda.SetParameters([]);

        Assert.Same(lambda, replay.LambdaSymbol);
        Assert.Same(syntax, replay.Syntax);
        Assert.True(parameters == replay.ParameterSyntaxes);
        Assert.True(original == replay.Parameters);
        Assert.True(replay.CandidateDelegates.IsEmpty);
        Assert.True(replay.SuppressedDiagnostics.IsEmpty);
        var diagnostics = new DiagnosticBag();
        replay.ReportSuppressedDiagnostics(diagnostics);
        Assert.True(diagnostics.IsEmpty);
    }

    [Fact]
    public void DeferredInferenceDiagnosticKeepsParameterAndLocation()
    {
        var syntax = Parse("value => value");
        var parameters = BoundUnboundFunctionExpression.GetParameterSyntaxes(syntax);
        var location = Assert.Single(parameters).Identifier.GetLocation();
        var candidate = Named("Core", "Handler");
        var lambda = new SourceLambdaSymbol([], candidate, Named("App", "Owner"));
        var diagnostic = new SuppressedLambdaDiagnostic("value", location);
        var replay = new BoundUnboundFunctionExpression(lambda, syntax, parameters, [candidate], [diagnostic]);
        Assert.Same(candidate, Assert.Single(replay.CandidateDelegates));
        Assert.Equal(new SuppressedLambdaDiagnostic("value", location), Assert.Single(replay.SuppressedDiagnostics));
        Assert.NotEqual(new SuppressedLambdaDiagnostic("other", location), diagnostic);

        var diagnostics = new DiagnosticBag();
        replay.ReportSuppressedDiagnostics(diagnostics);
        replay.ReportSuppressedDiagnostics(diagnostics);
        var reported = Assert.Single(diagnostics.AsEnumerable());
        Assert.Equal("RAV2200", reported.Id);
        Assert.Same(location, reported.Location);
        Assert.Equal("value", Assert.Single(reported.GetMessageArgs()));
    }

    private static FunctionExpressionSyntax Parse(string source) =>
        SyntaxTree.ParseText("let f = " + source).GetRoot().DescendantNodes().OfType<FunctionExpressionSyntax>().Single();
}
