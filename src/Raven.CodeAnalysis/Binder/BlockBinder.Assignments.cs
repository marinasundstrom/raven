using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

partial class BlockBinder : AssignmentServices
{
    private int _tempCounter;

    protected override BoundExpression BindAssignment(ExpressionSyntax leftSyntax, ExpressionSyntax rightSyntax,
        SyntaxNode node, SyntaxKind operatorTokenKind, BoundExpression? boundRight = null) =>
        new AssignmentBinding(this, this, _diagnostics).Bind(leftSyntax, rightSyntax, node, operatorTokenKind, boundRight);

    BoundExpression AssignmentServices.BindLeft(ExpressionSyntax syntax) => BindExpressionAllowingEvent(syntax);

    bool AssignmentServices.CanSubscribe(MethodSymbol accessor, SyntaxNode syntax) =>
        EnsureMemberAccessible(accessor, syntax.GetLocation(), GetSymbolKindForDiagnostic(accessor));

    private BoundExpression BindExpressionAllowingEvent(ExpressionSyntax syntax)
    {
        var bound = syntax switch
        {
            IdentifierNameSyntax identifier => BindIdentifierName(
                identifier,
                allowEventAccess: true,
                applyFlowNarrowing: false),
            MemberAccessExpressionSyntax memberAccess => BindMemberAccessExpression(memberAccess, allowEventAccess: true),
            MemberBindingExpressionSyntax memberBinding => BindMemberBindingExpression(memberBinding, allowEventAccess: true),
            _ => BindExpression(syntax)
        };

        CacheBoundNode(syntax, bound);
        return bound;
    }

    private BoundExpression ConvertValueForAssignment(BoundExpression value, TypeSymbol targetType, SyntaxNode syntax)
        => value.Type is null ? value : ConvertAssignmentInput(value, targetType, targetType, syntax, bindLambda: true);

    private BoundExpression ConvertAssignmentInput(BoundExpression value, TypeSymbol input, TypeSymbol storage,
        SyntaxNode syntax, bool bindLambda)
    {
        if (storage.TypeKind == TypeKind.Error || !ShouldAttemptConversion(value))
            return value;

        var right = bindLambda ? BindLambdaToDelegateIfNeeded(value, input) : value;
        if (!IsAssignable(input, right, out var conversion))
        {
            ReportCannotAssignFromTypeToType(right.Type ?? Compilation.ErrorTypeSymbol, input, syntax.GetLocation());
            return new BoundErrorExpression(storage, null, BoundExpressionReason.TypeMismatch);
        }
        return ApplyConversion(right, storage, conversion, syntax);
    }

    private SourceLocalSymbol CreateTempLocal(string nameHint, TypeSymbol type, SyntaxNode syntax)
    {
        var containingType = _containingSymbol.ContainingType as NamedTypeSymbol;
        var containingNamespace = _containingSymbol.ContainingNamespace;
        var name = $"<{nameHint}>__{_tempCounter++}";
        var location = syntax.GetLocation();
        var syntaxReferences = GetDeclaringSyntaxReferences(syntax);

        return new SourceLocalSymbol(
            name,
            type,
            isMutable: true,
            _containingSymbol,
            containingType,
            containingNamespace,
            [location],
            syntaxReferences,
            isImplicitlyDeclared: true);
    }
}
