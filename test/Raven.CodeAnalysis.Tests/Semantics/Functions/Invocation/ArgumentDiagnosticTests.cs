using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Semantics.Functions.Invocation;

[Trait("Target", "Shared")]
public sealed class ArgumentDiagnosticTests
{
    [Fact]
    public void OnlyErrorsOnArgumentsInTheCurrentTreeSuppressOverloadDiagnostics()
    {
        var call = ParseCall();
        var other = ParseCall();
        var arguments = call.ArgumentList.Arguments;
        var location = arguments[1].Expression.GetLocation();
        var diagnostics = new DiagnosticBag();

        diagnostics.Report(Error(other.ArgumentList.Arguments[1].Expression.GetLocation()));
        diagnostics.Report(Error(call.Expression.GetLocation()));
        diagnostics.Report(Error(Location.None));
        diagnostics.ReportAsyncLacksAwait("lambda expression", location);
        Assert.False(ArgumentDiagnostics.HasErrors(diagnostics, [], arguments));

        diagnostics.Report(Error(location));
        Assert.True(ArgumentDiagnostics.HasErrors(diagnostics, [], arguments));
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void ChecksReturnExpressionsInsideLambdaArguments(bool invalid)
    {
        var type = Named("Core", "Item");
        BoundExpression value = invalid ? new BoundErrorExpression(type) : new BoundDefaultValueExpression(type);
        var body = new BoundBlockExpression([new BoundReturnStatement(value)], type);
        var lambda = new BoundFunctionExpression([], type, body, type, type, [], []);
        var argument = new BoundArgument(lambda, RefKind.None, null);

        Assert.Equal(invalid, ArgumentDiagnostics.HasErrors(new DiagnosticBag(), [argument], default));
    }

    private static InvocationExpressionSyntax ParseCall() =>
        SyntaxTree.ParseText("Call(1, 2)", path: "same.rvn").GetRoot().DescendantNodes()
            .OfType<InvocationExpressionSyntax>().Single();

    private static Diagnostic Error(Location location) =>
        Diagnostic.Create(CompilerDiagnostics.CannotConvertFromTypeToType, location, "A", "B");
}
