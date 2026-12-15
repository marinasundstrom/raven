using System.Collections.Generic;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal abstract partial class BlockDeclarationBinder
{
    protected abstract void ValidateMatch(SyntaxNode syntax, SyntaxList<MatchArmSyntax> armSyntaxes,
        BoundExpression scrutinee, ImmutableArray<BoundMatchArm> arms);

    protected abstract BoundExpression BindLambdaToDelegateIfNeeded(BoundExpression expression, TypeSymbol targetType);

    private BoundStatement BindMatchStatement(MatchStatementSyntax syntax)
    {
        TypeSymbol? target = null;
        var tail = false;
        if (_containingSymbol is MethodSymbol method)
        {
            // The first yield may be inside the last match, before any arm has bound.
            MarkIteratorFromEnclosingSyntax(syntax);
            target = GetReturnTargetType(method);
            if (target.SpecialType is SpecialType.System_Void or SpecialType.System_Unit)
                target = null;
            tail = target is not null && !method.IsIterator && IsImplicitReturnTarget(syntax);
        }

        var (input, arms) = BindMatchCommon(syntax, syntax.Expression, syntax.Arms, true, false, tail ? target : null);
        if (tail)
        {
            if (MatchResultType(arms, false) is { } result)
                return new BoundExpressionStatement(new BoundMatchExpression(input, arms, result));
        }
        else if (target is not null && HasIgnoredMatchValue(arms))
            _diagnostics.ReportMatchStatementValueIgnored(syntax.MatchKeyword.GetLocation());

        return new BoundMatchStatement(input, arms);
    }

    private bool HasIgnoredMatchValue(ImmutableArray<BoundMatchArm> arms)
    {
        foreach (var arm in arms)
        {
            var value = arm.Expression;
            if (!BoundNodeFacts.IsAbruptExpression(value) && !HasBranchErrors(value) &&
                value.Type is { SpecialType: not SpecialType.System_Void and not SpecialType.System_Unit })
                return true;
        }
        return false;
    }

    protected BoundExpression BindMatchExpression(SyntaxNode syntax, ExpressionSyntax expression,
        SyntaxList<MatchArmSyntax> armSyntaxes, bool allowReturn)
    {
        var (input, arms) = BindMatchCommon(syntax, expression, armSyntaxes, allowReturn, true, GetTargetType(syntax));
        return new BoundMatchExpression(input, arms, MatchResultType(arms, true) ?? AsyncReturns.ErrorTypeSymbol);
    }

    private TypeSymbol? MatchResultType(ImmutableArray<BoundMatchArm> arms, bool requireValue)
    {
        List<TypeSymbol>? types = null;
        foreach (var arm in arms)
        {
            if (!BoundNodeFacts.IsAbruptExpression(arm.Expression))
                (types ??= new(arms.Length)).Add(arm.Expression.Type ?? AsyncReturns.ErrorTypeSymbol);
        }
        // A statement with only abrupt arms stays a statement. Expressions still need a type.
        if (types is null)
        {
            if (!requireValue)
                return null;
            types = new(arms.Length);
            foreach (var arm in arms)
                types.Add(arm.Expression.Type ?? AsyncReturns.ErrorTypeSymbol);
        }
        return TypeSymbolNormalization.GetBestCommonType(types, errorTypeSymbol: AsyncReturns.ErrorTypeSymbol);
    }

    private (BoundExpression Input, ImmutableArray<BoundMatchArm> Arms) BindMatchCommon(SyntaxNode syntax,
        ExpressionSyntax expression, SyntaxList<MatchArmSyntax> armSyntaxes, bool allowReturn, bool requireValue, TypeSymbol? target)
    {
        var input = BindExpression(expression);
        var builder = ImmutableArray.CreateBuilder<BoundMatchArm>(armSyntaxes.Count);
        foreach (var arm in armSyntaxes)
        {
            var scope = EnterBlockScope();
            try
            {
                if (BlockDeclarationSyntax.IsDeclarationBindingKeyword(arm.BindingKeyword.Kind))
                    CheckPatternBindingKeyword(arm.BindingKeyword, arm.Pattern);
                var pattern = BindHeaderPattern(arm.BindingKeyword.Kind, arm.Pattern, input.Type);
                RegisterConditionLocals(pattern);
                var guard = arm.WhenClause?.Guard is ExpressionSyntax test ? BindExpression(test) : null;
                var value = BindMatchValue(arm.Expression, pattern, input.Type, target, allowReturn, requireValue);
                builder.Add(new BoundMatchArm(pattern, guard, requireValue ? value.RequireValue() : value));
            }
            finally
            {
                ExitBlockScope(scope);
            }
        }
        var arms = builder.MoveToImmutable();
        ValidateMatch(syntax, armSyntaxes, input, arms);
        return (input, arms);
    }

    private BoundExpression BindMatchValue(ExpressionSyntax syntax, BoundPattern pattern, TypeSymbol? input,
        TypeSymbol? target, bool allowReturn, bool requireValue)
    {
        var value = !requireValue && syntax is BlockSyntax block
            ? BindBlock(block, allowReturn: true, isExpressionContext: false)
            : BindExpressionWithTargetType(syntax, target, allowReturn: allowReturn);

        // A bare case like None can need the concrete carrier established by the arm pattern.
        if (target is null && value is BoundUnionCaseExpression && input is NamedTypeSymbol union &&
            PatternUnion(pattern) is NamedTypeSymbol carrier &&
            (union.OriginalDefinition ?? union).MetadataIdentityEquals(carrier.OriginalDefinition ?? carrier))
        {
            target = union;
            RemoveCachedBoundNode(syntax);
            value = BindExpressionWithTargetType(syntax, target, allowReturn: allowReturn);
        }

        if (target is null || target.TypeKind == TypeKind.Error || BoundNodeFacts.IsAbruptExpression(value) || !ShouldAttemptConversion(value))
            return value;
        value = BindLambdaToDelegateIfNeeded(value, target);
        if (value.Type is not { } source || SymbolEqualityComparer.Default.Equals(source, target))
            return value;
        if (IsAssignable(target, source, out var conversion))
            return ApplyConversion(value, target, conversion, syntax);

        ReportCannotConvertFromTypeToType(source.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat),
            target.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat), syntax.GetLocation());
        return new BoundErrorExpression(target, null, BoundExpressionReason.TypeMismatch);
    }

    protected bool IsAssignable(TypeSymbol targetType, TypeSymbol sourceType, out Conversion conversion)
    {
        if (targetType.ContainsErrorType() || sourceType.ContainsErrorType())
        {
            conversion = new Conversion(isImplicit: true, isIdentity: true);
            return true;
        }

        conversion = BindingRuntime.ClassifyConversion(sourceType, targetType, true);
        return conversion.Exists && conversion.IsImplicit;
    }

    private static UnionSymbol? PatternUnion(BoundPattern pattern) => pattern switch
    {
        BoundCasePattern specific => specific.CaseSymbol.Union,
        BoundUnionMemberPattern member => member.MemberType.TryGetUnionCase()?.Union,
        BoundDeclarationPattern declaration => declaration.Type.TryGetUnionCase()?.Union,
        _ => null
    };
}
