using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

partial class BlockBinder
{
    private static string GetSymbolKindForDiagnostic(Symbol symbol)
    {
        return symbol switch
        {
            MethodSymbol method when method.MethodKind == MethodKind.Constructor => "constructor",
            MethodSymbol => "method",
            PropertySymbol => "property",
            FieldSymbol => "field",
            EventSymbol => "event",
            NamedTypeSymbol => "type",
            _ => "member"
        };
    }

    private bool ReportAmbiguousUnionCase(SyntaxNode call, string name, int? typeArgumentCount = null)
    {
        if (UnionCaseLookup.FindAmbiguity(this, _containingSymbol, name, typeArgumentCount) is not { } pair)
            return false;

        var (first, second) = UnionSymbolExtensions.FormatAmbiguousCasePair(pair.First, pair.Second);
        _diagnostics.ReportCallIsAmbiguous(first, second, call.GetLocation());
        return true;
    }

    private void ReportNullableValueMemberAccess(BoundExpression? receiver, SyntaxNode receiverSyntax)
    {
        if (receiver is null or BoundTypeExpression or BoundNamespaceExpression ||
            receiver.Type is not { IsNullable: true } type)
        {
            return;
        }

        _diagnostics.ReportNullableValueMemberAccess(
            type.ToDisplayStringForDiagnostics(SymbolDisplayFormat.MinimallyQualifiedFormat),
            receiverSyntax.GetLocation());
    }

    private static bool HasExpressionErrors(BoundExpression expression)
        => ArgumentDiagnostics.HasExpressionErrors(expression);

    private BoundErrorExpression AsErrorExpression(BoundExpression expression)
    {
        return expression as BoundErrorExpression
            ?? new BoundErrorExpression(
                expression.Type ?? Compilation.ErrorTypeSymbol,
                null,
                BoundExpressionReason.OtherError);
    }
}
