using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal abstract partial class BlockDeclarationBinder
{
    protected abstract TypeSymbol BindLocalAnnotation(TypeSyntax syntax, Location location);
    protected abstract BoundExpression BindLocalValue(ExpressionSyntax syntax, TypeSymbol? target);
    protected abstract BoundExpression BindLocalMethodGroup(BoundMethodGroupExpression group, NamedTypeSymbol? target, ExpressionSyntax syntax);
    protected abstract bool TryConvertValue(BoundExpression value, TypeSymbol type, ExpressionSyntax syntax, out BoundExpression result);
    protected abstract void ReportInvalidInitializer(BoundExpression value, TypeSymbol type, Location location);
    protected abstract bool TryEvaluateInitializer(BoundExpression value, ExpressionSyntax syntax, out object? constant);

    private LocalInitializerBinding BindLocalInitializer(VariableDeclaratorSyntax syntax, VariableDeclarationSyntax declaration, bool discard = false)
    {
        var annotation = syntax.TypeAnnotation?.Type;
        var location = annotation?.GetLocation() ?? declaration.BindingKeyword.GetLocation();
        var target = annotation is null ? null : BindLocalAnnotation(annotation, location);
        var initializer = syntax.Initializer?.Value;
        var name = syntax.Identifier.ValueText;
        var services = (TypeSyntaxLookupServices)BindingRuntime;
        MethodSymbol? function = null;
        TypeSymbol? originalType = null;
        TypeSymbol type;
        BoundExpression value;
        if (initializer is null)
        {
            type = target ?? services.ErrorTypeSymbol;
            _diagnostics.ReportLocalVariableMustBeInitialized(name, syntax.Identifier.GetLocation());
            value = new BoundErrorExpression(type, null, BoundExpressionReason.OtherError);
        }
        else
        {
            value = BindLocalValue(initializer, target);
            originalType = value.Type;
            if (target is not null)
                type = target;
            else if (value is BoundFunctionExpression { Symbol: MethodSymbol method } &&
                !method.TypeParameters.IsDefaultOrEmpty && IsExplicitFunction(initializer))
            {
                function = method;
                type = services.GetSpecialType(SpecialType.System_Object);
            }
            else if (value is BoundMethodGroupExpression group)
            {
                var inferred = group.DelegateType is NamedTypeSymbol { TypeKind: TypeKind.Delegate } candidate ? candidate : null;
                value = BindLocalMethodGroup(group, inferred, initializer);
                type = inferred ?? services.ErrorTypeSymbol;
            }
            else
                type = originalType is null ? services.ErrorTypeSymbol : TypeSymbolNormalization.NormalizeForInference(originalType);
        }

        object? constant = null;
        var computed = false;
        if (initializer is not null && type.TypeKind != TypeKind.Error && function is null && ShouldAttemptConversion(value))
        {
            if (!TryConvertValue(value, type, initializer, out var assigned))
            {
                if (TryEvaluateInitializer(assigned, initializer, out var raw) && raw is not null &&
                    ConstantValueEvaluator.TryConvert(type, raw, out constant))
                {
                    computed = true;
                    if (assigned is BoundLiteralExpression literal)
                        assigned = new BoundLiteralExpression(literal.Kind, constant ?? literal.Value, literal.Type!, type);
                }
                else
                {
                    ReportInvalidInitializer(assigned, type, initializer.GetLocation());
                    assigned = new BoundErrorExpression(type, null, BoundExpressionReason.TypeMismatch);
                }
            }
            value = assigned;
        }

        type = ValidateLocalType(type, location);
        if (declaration.ScopedKeyword.Kind == SyntaxKind.ScopedKeyword && type is not RefTypeSymbol &&
            type.TypeKind != TypeKind.Error && !SemanticFacts.MayBeRefLike(type))
            _diagnostics.ReportScopedModifierRequiresRefLikeTypeOrReference(declaration.ScopedKeyword.GetLocation());

        if (initializer is not null)
        {
            if (!computed && declaration.BindingKeyword.Kind == SyntaxKind.ConstKeyword &&
                type.TypeKind != TypeKind.Error && value is not BoundErrorExpression)
            {
                if (!TryEvaluateInitializer(value, initializer, out var raw))
                    _diagnostics.ReportConstLocalMustBeConstant(name, initializer.GetLocation());
                else if (!ConstantValueEvaluator.TryConvert(type, raw, out constant))
                    _diagnostics.ReportConstLocalCannotConvert(name, type.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat), initializer.GetLocation());
            }
            CacheBoundNode(initializer, value);
        }

        if (discard)
            return new LocalInitializerBinding(type, value, constant, null, null, null, false);

        var isFixed = initializer is PrefixOperatorExpressionSyntax { Kind: SyntaxKind.FixedExpression };
        var address = isFixed ? GetAddressOperand(value) : null;
        var pinned = address is not null && type.TypeKind != TypeKind.Error
            ? new SourceLocalSymbol($"<{name}>pinned", address.Type!, true, _containingSymbol,
                _containingSymbol.ContainingType as NamedTypeSymbol, _containingSymbol.ContainingNamespace, [], [])
            : null;
        var dispose = !isFixed && declaration.Parent is UseDeclarationStatementSyntax && ValidateUseTarget(syntax, originalType, type);
        return new LocalInitializerBinding(type, value, constant, function, address, pinned, dispose);
    }

    private static bool IsExplicitFunction(ExpressionSyntax syntax) => syntax switch
    {
        ParenthesizedFunctionExpressionSyntax p => p.FuncKeyword.Kind == SyntaxKind.FuncKeyword,
        SimpleFunctionExpressionSyntax s => s.FuncKeyword.Kind == SyntaxKind.FuncKeyword,
        _ => false
    };

    protected static bool ShouldAttemptConversion(BoundExpression expression) =>
        expression is BoundMethodGroupExpression ||
        expression is not BoundErrorExpression && expression.Type is { } type && !type.ContainsErrorType();

    private static BoundAddressOfExpression? GetAddressOperand(BoundExpression expression)
    {
        while (expression is BoundConversionExpression conversion)
            expression = conversion.Expression;
        return expression as BoundAddressOfExpression;
    }
}
