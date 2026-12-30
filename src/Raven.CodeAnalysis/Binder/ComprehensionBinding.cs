using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface ComprehensionServices
{
    BlockDeclarationState Declarations { get; }
    LocalSymbol CreateIterationLocal(string? name, TypeSymbol type, SyntaxNode syntax);
    void Register(IdentifierNameSyntax syntax, LocalSymbol local);
    BoundExpression BindPatternFilter(SyntaxToken keyword, PatternSyntax syntax, LocalSymbol local);
    BoundExpression BindFilter(ExpressionSyntax syntax);
    BoundExpression CombineFilters(BoundExpression pattern, BoundExpression filter);
    BoundExpression BindSelector(ExpressionSyntax syntax, TypeSymbol? target);
    BoundExpression ConvertSelector(ExpressionSyntax syntax, BoundExpression expression, TypeSymbol target);
}

internal readonly record struct ComprehensionBody(LocalSymbol Local, BoundExpression? Condition,
    BoundExpression Selector, BoundExpression? Value);

internal static class ComprehensionBinding
{
    internal static ComprehensionBody Bind(ComprehensionServices services, DiagnosticBag diagnostics,
        CollectionElementSyntax syntax, SyntaxToken keyword, ExpressionOrPatternSyntax target, TypeSymbol iterationType,
        ExpressionSyntax? filter, ExpressionSyntax selector, TypeSymbol? selectorType,
        ExpressionSyntax? value, TypeSymbol? valueType)
    {
        var local = IterationLocal(services, syntax, target, iterationType);
        BoundExpression? condition = null;
        switch (target)
        {
            case IdentifierNameSyntax name:
                if (keyword.Kind == SyntaxKind.VarKeyword)
                    diagnostics.ReportForIdentifierBindingKeywordMustBeValOrLet(name.Identifier.ValueText, keyword.GetLocation());
                services.Register(name, local);
                break;
            case DiscardPatternSyntax:
                break;
            case PatternSyntax pattern:
                condition = services.BindPatternFilter(keyword, pattern, local);
                break;
            default:
                diagnostics.ReportLeftOfAssignmentMustBeAVariablePropertyOrIndexer(target.GetLocation());
                break;
        }

        if (filter is not null)
        {
            var test = services.BindFilter(filter);
            condition = condition is null ? test : services.CombineFilters(condition, test);
        }

        var first = BindSelector(services, selector, selectorType, value is not null);
        var second = value is null ? null : BindSelector(services, value, valueType, true);
        return new ComprehensionBody(local, condition, first, second);
    }

    private static LocalSymbol IterationLocal(ComprehensionServices services, SyntaxNode syntax,
        ExpressionOrPatternSyntax target, TypeSymbol type)
    {
        if (target is not IdentifierNameSyntax identifier || string.IsNullOrWhiteSpace(identifier.Identifier.ValueText))
            return services.CreateIterationLocal(null, type, syntax);

        // Inference and target typing must share the slot referenced by cached selectors.
        var declarations = services.Declarations;
        if (declarations.TryGetDeclaredLocal(syntax, out var existing) && SymbolEqualityComparer.Default.Equals(existing.Type, type))
            return existing;

        var local = services.CreateIterationLocal(identifier.Identifier.ValueText, type, syntax);
        declarations.AddDeclaredLocal(local, syntax);
        return local;
    }

    private static BoundExpression BindSelector(ComprehensionServices services, ExpressionSyntax syntax,
        TypeSymbol? target, bool convert)
    {
        if (target is null || target.TypeKind == TypeKind.Error)
            return services.BindSelector(syntax, null);
        var expression = services.BindSelector(syntax, target);
        return convert && expression.Type is { TypeKind: not TypeKind.Error }
            ? services.ConvertSelector(syntax, expression, target)
            : expression;
    }
}
