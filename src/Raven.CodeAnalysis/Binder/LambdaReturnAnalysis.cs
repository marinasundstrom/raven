using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal interface LambdaReturnServices
{
    bool RequiresDiagnostic(BoundExpression expression, TypeSymbol targetType);
    void ReportConversion(BoundExpression expression, TypeSymbol targetType, Location location);
}

internal sealed class LambdaReturnAnalysis(
    LambdaReturnServices services, DiagnosticBag diagnostics, TypeSymbol expected) : BoundTreeWalker
{
    internal static void ReportDiagnostics(AsyncReturnTypeServices compilation, LambdaReturnServices services,
        DiagnosticBag diagnostics, BoundFunctionExpression lambda, TypeSymbol targetType)
    {
        if (targetType is NullableTypeSymbol nullable)
            targetType = nullable.UnderlyingType;

        if (targetType is not NamedTypeSymbol { TypeKind: TypeKind.Delegate } delegateType ||
            delegateType.GetDelegateInvokeMethod() is not { } invoke)
            return;

        var expected = invoke.ReturnType;
        if (lambda.Symbol is MethodSymbol { IsAsync: true })
            expected = AsyncReturnTypeUtilities.ExtractAsyncResultType(compilation, expected) ?? expected;

        if (expected.TypeKind == TypeKind.Error || expected is TypeParameterSymbol)
            return;

        new LambdaReturnAnalysis(services, diagnostics, expected).VisitExpression(lambda.Body);
    }

    public override void VisitReturnStatement(BoundReturnStatement node)
    {
        if (node.Expression is not { } expression)
            return;

        if (node.ExpressionSyntax is { } syntax && services.RequiresDiagnostic(expression, expected))
        {
            var location = syntax.GetLocation();
            if (!AlreadyReported(location))
                services.ReportConversion(expression, expected, location);
        }

        VisitExpression(expression);
    }

    private bool AlreadyReported(Location location)
    {
        foreach (var diagnostic in diagnostics.AsEnumerable())
        {
            if (diagnostic.Descriptor == CompilerDiagnostics.CannotConvertFromTypeToType &&
                diagnostic.Location.SourceTree == location.SourceTree &&
                diagnostic.Location.SourceSpan == location.SourceSpan)
                return true;
        }

        return false;
    }

    public override void VisitFunctionExpression(BoundFunctionExpression node) { }
    public override void VisitFunctionStatement(BoundFunctionStatement node) { }
}
