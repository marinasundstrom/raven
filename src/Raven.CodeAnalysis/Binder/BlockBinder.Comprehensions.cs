using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

partial class BlockBinder : ComprehensionServices
{
    BlockDeclarationState ComprehensionServices.Declarations => _declarationState;

    LocalSymbol ComprehensionServices.CreateIterationLocal(string? name, TypeSymbol type, SyntaxNode syntax)
        => CreateTempLocal(name ?? $"__item{_tempCounter++}", type, syntax);

    void ComprehensionServices.Register(IdentifierNameSyntax syntax, LocalSymbol local)
    {
        RegisterLocalForCurrentLookup(syntax.Identifier.ValueText, local);
        OnComprehensionTargetBound(syntax, local);
    }

    BoundExpression ComprehensionServices.BindPatternFilter(SyntaxToken keyword, PatternSyntax syntax, LocalSymbol local)
    {
        if (BlockDeclarationSyntax.IsDeclarationBindingKeyword(keyword.Kind))
            CheckPatternBindingKeyword(keyword, syntax);
        return BindPatternTest(keyword, syntax, new BoundLocalAccess(local));
    }

    BoundExpression ComprehensionServices.BindFilter(ExpressionSyntax syntax)
    {
        using var scope = PushTargetType(null);
        return BindBooleanComprehensionCondition(syntax);
    }

    BoundExpression ComprehensionServices.CombineFilters(BoundExpression pattern, BoundExpression filter)
    {
        var boolean = Compilation.GetSpecialType(SpecialType.System_Boolean);
        return BoundBinaryOperator.TryLookup(Compilation, SyntaxKind.AmpersandAmpersandToken, boolean, boolean, out var op)
            ? new BoundBinaryExpression(pattern, op, filter)
            : filter;
    }

    BoundExpression ComprehensionServices.BindSelector(ExpressionSyntax syntax, TypeSymbol? target)
        => target is null ? BindExpressionWithoutTargetType(syntax) : BindExpressionWithTargetType(syntax, target);

    BoundExpression ComprehensionServices.ConvertSelector(ExpressionSyntax syntax, BoundExpression expression, TypeSymbol target)
        => ShouldAttemptConversion(expression) && IsAssignable(target, expression.Type!, out var conversion)
            ? ApplyConversion(expression, target, conversion, syntax)
            : expression;
}
