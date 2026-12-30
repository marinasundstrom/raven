using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.Diagnostics;

public sealed class PreferIsNullOverEqualityAnalyzer : DiagnosticAnalyzer
{
    public const string DiagnosticId = "RAV9015";

    private static readonly DiagnosticDescriptor Descriptor = DiagnosticDescriptor.Create(
        id: DiagnosticId,
        title: "Use 'is null' for null identity checks",
        description: null,
        helpLinkUri: string.Empty,
        messageFormat: "This comparison may call a custom equality operator. Use 'is null' or 'is not null' to test null identity.",
        category: "Typing",
        defaultSeverity: DiagnosticSeverity.Warning);

    public override void Initialize(AnalysisContext context)
        => context.RegisterSyntaxNodeAction(
            AnalyzeBinaryExpression,
            SyntaxKind.EqualsExpression,
            SyntaxKind.NotEqualsExpression);

    private static void AnalyzeBinaryExpression(SyntaxNodeAnalysisContext context)
    {
        if (context.Node is not InfixOperatorExpressionSyntax binary)
            return;

        if (binary.OperatorToken.Kind is not (SyntaxKind.EqualsEqualsToken or SyntaxKind.NotEqualsToken))
            return;

        var leftIsNull = IsNullLiteral(binary.Left);
        if (!leftIsNull && !IsNullLiteral(binary.Right))
            return;

        var comparedExpression = leftIsNull ? binary.Right : binary.Left;
        var comparedType = context.SemanticModel.GetTypeInfo(comparedExpression).Type;
        if (comparedType is null || comparedType.TypeKind == TypeKind.Error)
            return;

        if (IsPointerLike(comparedType))
            return;

        context.ReportDiagnostic(Diagnostic.Create(Descriptor, binary.GetLocation()));
    }

    private static bool IsNullLiteral(ExpressionSyntax expression)
    {
        while (expression is ParenthesizedExpressionSyntax parenthesized)
            expression = parenthesized.Expression;

        return expression.Kind == SyntaxKind.NullLiteralExpression;
    }

    private static bool IsPointerLike(TypeSymbol type)
    {
        return type is PointerTypeSymbol or AddressTypeSymbol or RefTypeSymbol;
    }
}
