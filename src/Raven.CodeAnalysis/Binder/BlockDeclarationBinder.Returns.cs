using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal abstract partial class BlockDeclarationBinder
{
    private SyntaxNode? _bodyWithoutYield;

    protected abstract void ReportInvalidConversion(BoundExpression expression, TypeSymbol type, Location location);
    protected abstract bool ReportStructUnionReturnMayBeDefault(TypeSymbol returnType, BoundExpression expression, SyntaxNode? syntaxNode);

    protected BoundStatement BindReturnStatement(ReturnStatementSyntax syntax)
    {
        if (_expressionContextDepth > 0)
            _diagnostics.ReportReturnStatementInExpression(syntax.ReturnKeyword.GetLocation());
        if (syntax.Expression is null && _containingSymbol is SynthesizedMainMethodSymbol or SynthesizedMainAsyncMethodSymbol)
            _diagnostics.ReportExpressionExpected(syntax.ReturnKeyword.GetLocation());

        return new BoundReturnStatement(BindReturnValue(syntax.Expression, syntax), syntax.Expression);
    }

    protected BoundExpression BindReturnExpression(ReturnExpressionSyntax syntax)
    {
        var value = BindReturnValue(syntax.Expression, syntax);
        var target = GetTargetType(syntax);
        if (target is NullableTypeSymbol nullable)
            target = nullable.UnderlyingType;
        if (target is null && _containingSymbol is MethodSymbol method)
            target = GetReturnTargetType(method);
        target ??= ((TypeSyntaxLookupServices)BindingRuntime).GetSpecialType(SpecialType.System_Unit);
        return new BoundReturnExpression(value, target);
    }

    protected TypeSymbol? GetContainingReturnTargetType() => _containingSymbol switch
    {
        MethodSymbol method => GetReturnTargetType(method),
        PropertySymbol property => property.Type,
        _ => null
    };

    protected TypeSymbol GetReturnTargetType(MethodSymbol method)
        => ReturnTypes(method).Context;

    private (TypeSymbol Context, TypeSymbol Result) ReturnTypes(MethodSymbol method)
    {
        var declared = method.ReturnType;
        if (!method.IsAsync || declared is null or ErrorTypeSymbolImplementation ||
            method is SourceMethodSymbol { HasAsyncReturnTypeError: true } or SourceLambdaSymbol { HasAsyncReturnTypeError: true } ||
            AsyncReturnTypeUtilities.ExtractAsyncResultType(AsyncReturns, declared) is not { } result)
            return (declared!, declared!);

        // A non-generic task can be returned directly, but a bare return supplies unit.
        return (result.SpecialType is SpecialType.System_Unit or SpecialType.System_Void ? declared : result, result);
    }

    private BoundExpression? BindReturnValue(ExpressionSyntax? operand, SyntaxNode syntax)
    {
        var method = _containingSymbol as MethodSymbol;
        if (method is not null)
        {
            MarkIteratorFromEnclosingSyntax(syntax);
            if (method.IsIterator)
            {
                if (operand is null)
                    return null;
                var invalid = BindExpressionWithTargetType(operand, null, allowReturn: false);
                _diagnostics.ReportIteratorReturnCannotHaveExpression(operand.GetLocation());
                return invalid;
            }
        }

        var property = _containingSymbol as PropertySymbol;
        var (context, target) = method is null ? (property?.Type, property?.Type) : ReturnTypes(method);
        BoundExpression? value = null;
        if (operand is not null)
        {
            // A cached payload may predate the contextual type for a target-typed case.
            RemoveCachedBoundNode(operand);
            value = BindExpressionWithTargetType(operand, context, allowReturn: false);
        }

        if (method is SourceMethodSymbol { HasAsyncReturnTypeError: true } or SourceMethodSymbol { ShouldDeferAsyncReturnDiagnostics: true }
            or SourceLambdaSymbol { HasAsyncReturnTypeError: true } or SourceLambdaSymbol { ShouldDeferAsyncReturnDiagnostics: true })
            return value is null ? null : ValidateByRefReturnExpression(method, value, operand ?? syntax);

        if (target is null)
            return value;
        if (value is null || operand is null)
            return BindEmptyReturn(method, target, syntax);

        if (method is { IsAsync: true } && AsyncReturnTypeUtilities.IsNonGenericTaskLike(method.ReturnType))
        {
            if (!TryConvertTaskLikeAsyncReturnExpression(method, value, operand, out value))
                _diagnostics.ReportAsyncTaskReturnCannotHaveExpression(
                    method.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat), operand.GetLocation());
        }
        else
        {
            var convert = ShouldAttemptConversion(value) && target.TypeKind != TypeKind.Error;
            if (convert && !TryConvertValue(value, target, operand, out value))
                ReportInvalidConversion(value, target, operand.GetLocation());
            if ((method is not null || convert) && ReportStructUnionReturnMayBeDefault(target, value, operand))
                value = new BoundErrorExpression(target, null, BoundExpressionReason.OtherError);
        }

        return method is null ? value : ValidateByRefReturnExpression(method, value, operand);
    }

    private BoundExpression? BindEmptyReturn(MethodSymbol? method, TypeSymbol target, SyntaxNode syntax)
    {
        var unit = ((TypeSyntaxLookupServices)BindingRuntime).GetSpecialType(SpecialType.System_Unit);
        if (!target.ContainsErrorType() && !unit.ContainsErrorType())
        {
            var conversion = BindingRuntime.ClassifyConversion(unit, target, includeUserDefined: true);
            if (!conversion.Exists || !conversion.IsImplicit)
            {
                _diagnostics.ReportCannotConvertFromTypeToType(
                    unit.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat),
                    target.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat), syntax.GetLocation());
                return null;
            }
        }

        return method is { IsAsync: true } && !AsyncReturnTypeUtilities.IsNonGenericTaskLike(method.ReturnType) &&
            SymbolEqualityComparer.Default.Equals(target, unit) ? new BoundUnitExpression(unit) : null;
    }

    protected bool TryConvertTaskLikeAsyncReturnExpression(MethodSymbol method, BoundExpression expression,
        SyntaxNode syntax, out BoundExpression converted)
    {
        converted = expression;
        if (!method.IsAsync || method.ReturnType is not { TypeKind: not TypeKind.Error } target ||
            expression.Type is not { TypeKind: not TypeKind.Error } source ||
            !AsyncReturnTypeUtilities.IsNonGenericTaskLike(target))
            return false;

        var conversion = BindingRuntime.ClassifyConversion(source, target, includeUserDefined: true);
        if (!conversion.Exists || !conversion.IsImplicit)
            return false;
        converted = ApplyConversion(expression, target, conversion, syntax);
        return true;
    }

    protected BoundExpression ValidateByRefReturnExpression(MethodSymbol method, BoundExpression expression, SyntaxNode syntax)
    {
        if (method.ReturnType is not RefTypeSymbol target)
            return expression;

        switch (GetAddressOperand(expression)?.Storage)
        {
            case BoundLocalAccess local:
                _diagnostics.ReportByRefReturnCannotReferenceLocal(local.Local.Name, syntax.GetLocation());
                break;
            case BoundParameterAccess { Parameter.RefKind: RefKind.None } parameter:
                _diagnostics.ReportByRefReturnCannotReferenceValueParameter(parameter.Parameter.Name, syntax.GetLocation());
                break;
            default:
                return expression;
        }
        return new BoundErrorExpression(target, null, BoundExpressionReason.TypeMismatch);
    }

    protected void MarkIteratorFromEnclosingSyntax(SyntaxNode syntax)
    {
        if (_containingSymbol is not MethodSymbol { IsIterator: false })
            return;

        for (var current = syntax.Parent; current is not null; current = current.Parent)
        {
            if (ReferenceEquals(current, _bodyWithoutYield))
                return;
            SyntaxNode? body = current switch
            {
                FunctionExpressionSyntax function => function.Body ?? (SyntaxNode?)function.ExpressionBody?.Expression,
                FunctionStatementSyntax function => function.Body ?? (SyntaxNode?)function.ExpressionBody?.Expression,
                BaseMethodDeclarationSyntax method => method.Body ?? (SyntaxNode?)method.ExpressionBody?.Expression,
                AccessorDeclarationSyntax accessor => accessor.Body ?? (SyntaxNode?)accessor.ExpressionBody?.Expression,
                _ => null
            };
            if (body is null)
                continue;
            if (Compilation.ContainsYieldOutsideNestedFunctions(body))
                ResolveIteratorInfoForCurrentMethod();
            else
                _bodyWithoutYield = body;
            return;
        }
    }

    protected (IteratorMethodKind Kind, TypeSymbol ElementType) ResolveIteratorInfoForCurrentMethod()
    {
        if (_containingSymbol is not MethodSymbol method)
            return (IteratorMethodKind.None, AsyncReturns.ErrorTypeSymbol);

        var result = ResolveIteratorInfo(method);

        if (result.Kind != IteratorMethodKind.None)
        {
            switch (_containingSymbol)
            {
                case SourceMethodSymbol sourceMethod:
                    sourceMethod.MarkIterator(result.Kind, result.ElementType);
                    break;
                case SourceLambdaSymbol sourceLambda:
                    sourceLambda.MarkIterator(result.Kind, result.ElementType);
                    break;
            }
        }

        return result;
    }

    private (IteratorMethodKind Kind, TypeSymbol ElementType) ResolveIteratorInfo(MethodSymbol method)
    {
        var returnType = method.ReturnType;
        if (method.IsAsync && AsyncReturnTypeUtilities.TryGetRuntimeIterator(AsyncReturns, returnType, out var selectedKind, out var selectedElement))
            return (selectedKind, selectedElement);

        var signature = IteratorAnalysis.Classify(AsyncReturns, returnType);
        return (signature.Kind, signature.ElementType);
    }
}
