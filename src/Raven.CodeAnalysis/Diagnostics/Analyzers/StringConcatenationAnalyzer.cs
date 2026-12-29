namespace Raven.CodeAnalysis.Diagnostics;

/// <summary>
/// Reports string concatenations that can be rewritten as interpolated strings.
/// </summary>
public sealed class StringConcatenationAnalyzer : DiagnosticAnalyzer
{
    public const string DiagnosticId = "RAV9021";
    public const string MergeDiagnosticId = "RAV9022";

    private static readonly DiagnosticDescriptor InterpolationDescriptor = DiagnosticDescriptor.Create(
        id: DiagnosticId,
        title: "String concatenation can be an interpolated string",
        description: null,
        helpLinkUri: string.Empty,
        messageFormat: "String concatenation can be simplified to an interpolated string.",
        category: "Style",
        defaultSeverity: DiagnosticSeverity.Info);

    private static readonly DiagnosticDescriptor MergeDescriptor = DiagnosticDescriptor.Create(
        id: MergeDiagnosticId,
        title: "String concatenation can be merged",
        description: null,
        helpLinkUri: string.Empty,
        messageFormat: "String concatenation can be simplified to a single string literal.",
        category: "Style",
        defaultSeverity: DiagnosticSeverity.Info);

    // The right side of += already receives its own add-expression visit.
    public override void Initialize(AnalysisContext context) =>
        context.RegisterSyntaxNodeAction(AnalyzeAddExpression, SyntaxKind.AddExpression);

    private static void AnalyzeAddExpression(SyntaxNodeAnalysisContext context)
    {
        var model = context.SemanticModel;
        if (context.Node is not InfixOperatorExpressionSyntax add || !IsStringType(model.GetTypeInfo(add).Type))
            return;

        if (CanMergeIntoStringText(add.Left, model) && CanMergeIntoStringText(add.Right, model))
        {
            context.ReportDiagnostic(Diagnostic.Create(MergeDescriptor, add.OperatorToken.GetLocation()));
            return;
        }

        if (add.Parent is InfixOperatorExpressionSyntax { Kind: SyntaxKind.AddExpression } parent &&
            IsStringType(model.GetTypeInfo(parent).Type))
            return;

        if (NeedsInterpolation(add.Left, model) || NeedsInterpolation(add.Right, model))
            context.ReportDiagnostic(Diagnostic.Create(InterpolationDescriptor, add.GetLocation()));
    }

    private static bool NeedsInterpolation(ExpressionSyntax expression, SemanticModel model) =>
        expression is InfixOperatorExpressionSyntax { Kind: SyntaxKind.AddExpression } add &&
        IsStringType(model.GetTypeInfo(add).Type)
            ? NeedsInterpolation(add.Left, model) || NeedsInterpolation(add.Right, model)
            : !CanMergeIntoStringText(expression, model);

    internal static bool IsStringType(TypeSymbol? type) => type?.SpecialType == SpecialType.System_String;

    internal static bool CanMergeIntoStringText(ExpressionSyntax expression, SemanticModel semanticModel)
    {
        while (expression is ParenthesizedExpressionSyntax parenthesized)
            expression = parenthesized.Expression;

        if (expression is LiteralExpressionSyntax literal)
            return literal.Kind == SyntaxKind.StringLiteralExpression || CanFormatConstant(literal.Token.Value);

        var symbol = semanticModel.GetSymbolInfo(expression).Symbol;
        return (symbol?.UnderlyingSymbol ?? symbol) switch
        {
            LocalSymbol { IsConst: true } local => CanFormatConstant(local.ConstantValue),
            FieldSymbol { IsConst: true } constantField => CanFormatConstant(constantField.GetConstantValue()),
            _ => false
        };
    }

    private static bool CanFormatConstant(object? value) =>
        value is null or string or char or bool or sbyte or byte or short or ushort or int or uint or long or ulong or nint or nuint;
}
