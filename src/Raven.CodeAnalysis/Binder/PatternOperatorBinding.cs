using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface PatternOperatorServices
{
    TypeSymbol ObjectType { get; }
    TypeSymbol ErrorType { get; }
    BoundPattern BindArgument(PatternSyntax syntax, TypeSymbol? expected);
    BoundExpression BindCondition(ExpressionSyntax syntax);
    BoundExpression BindOperand(ExpressionSyntax syntax);
}

internal static class PatternOperatorBinding
{
    internal static BoundPattern Bind(PatternOperatorServices services, DiagnosticBag diagnostics,
        PatternSyntax syntax, TypeSymbol? input)
    {
        switch (syntax)
        {
            case ParenthesizedPatternSyntax group:
                return services.BindArgument(group.Pattern, input);
            case DiscardPatternSyntax:
                return new BoundDiscardPattern(services.ObjectType);
            case GuardedPatternSyntax guarded:
                var pattern = services.BindArgument(guarded.Pattern, input);
                var guard = guarded.WhenClause.Guard;
                var test = guard is PatternSyntax nested ? services.BindArgument(nested, input) : null;
                var condition = guard is ExpressionSyntax expression ? services.BindCondition(expression) : null;
                return new BoundGuardedPattern(pattern, test, condition, pattern.Reason);
            case UnaryPatternSyntax { Kind: SyntaxKind.NotPattern } unary:
                return new BoundNotPattern(services.BindArgument(unary.Pattern, input));
            case BinaryPatternSyntax binary:
                var left = services.BindArgument(binary.Left, input);
                var expected = binary.Kind == SyntaxKind.AndPattern && left is BoundDeclarationPattern declaration &&
                    binary.Right is DictionaryPatternSyntax or SequencePatternSyntax ? declaration.DeclaredType : input;
                var right = services.BindArgument(binary.Right, expected);
                return binary.Kind switch
                {
                    SyntaxKind.AndPattern => new BoundAndPattern(left, right),
                    SyntaxKind.OrPattern => new BoundOrPattern(left, right),
                    _ => Unsupported(services, diagnostics, syntax)
                };
            case ComparisonPatternSyntax comparison:
                return Compare(services, diagnostics, comparison, (input ?? services.ObjectType).GetNonNullableType());
            case RangePatternSyntax range:
                return BindRange(services, diagnostics, range, (input ?? services.ObjectType).GetNonNullableType());
            default:
                return Unsupported(services, diagnostics, syntax);
        }
    }

    private static BoundPattern Unsupported(PatternOperatorServices services, DiagnosticBag diagnostics, PatternSyntax syntax)
    {
        diagnostics.ReportInvalidExpressionTerm(syntax.Kind, syntax.GetLocation());
        return new BoundDiscardPattern(services.ErrorType, BoundExpressionReason.UnsupportedOperation);
    }

    private static BoundPattern Compare(PatternOperatorServices services, DiagnosticBag diagnostics,
        ComparisonPatternSyntax syntax, TypeSymbol input)
    {
        BoundComparisonPatternOperator? operation = syntax.Kind switch
        {
            SyntaxKind.EqualsPattern => BoundComparisonPatternOperator.Equals,
            SyntaxKind.NotEqualsPattern => BoundComparisonPatternOperator.NotEquals,
            SyntaxKind.GreaterThanPattern => BoundComparisonPatternOperator.GreaterThan,
            SyntaxKind.GreaterThanOrEqualPattern => BoundComparisonPatternOperator.GreaterThanOrEqual,
            SyntaxKind.LessThanPattern => BoundComparisonPatternOperator.LessThan,
            SyntaxKind.LessThanOrEqualPattern => BoundComparisonPatternOperator.LessThanOrEqual,
            _ => null
        };
        if (operation is not { } op)
            return Unsupported(services, diagnostics, syntax);

        var expression = syntax.Expression;
        var value = services.BindOperand(expression);
        var reason = CheckOperand(diagnostics, input, expression, value);
        if (reason == BoundExpressionReason.None &&
            op is not (BoundComparisonPatternOperator.Equals or BoundComparisonPatternOperator.NotEquals) &&
            !IsOrderable(input))
        {
            diagnostics.ReportComparisonPatternNotSupported(syntax.OperatorToken, Display(input), syntax.GetLocation());
            reason = BoundExpressionReason.TypeMismatch;
        }
        return new BoundComparisonPattern(input, op, value, reason);
    }

    private static BoundRangePattern BindRange(PatternOperatorServices services, DiagnosticBag diagnostics,
        RangePatternSyntax syntax, TypeSymbol input)
    {
        var exclusive = syntax.EqualsToken.Kind != SyntaxKind.EqualsToken;
        if (!IsOrderable(input))
        {
            if (input.TypeKind != TypeKind.Error)
                diagnostics.ReportComparisonPatternNotSupported(syntax.DotDotToken, Display(input), syntax.GetLocation());
            return new BoundRangePattern(input, null, null, exclusive, BoundExpressionReason.TypeMismatch);
        }

        // Each endpoint has its own diagnostic location, even when both are invalid.
        BoundExpression? lower = null;
        BoundExpression? upper = null;
        var reason = BoundExpressionReason.None;
        if (syntax.LowerBound is { } start)
        {
            lower = services.BindOperand(start);
            reason = CheckOperand(diagnostics, input, start, lower);
        }
        if (syntax.UpperBound is { } end)
        {
            upper = services.BindOperand(end);
            var upperReason = CheckOperand(diagnostics, input, end, upper);
            if (reason == BoundExpressionReason.None)
                reason = upperReason;
        }
        return new BoundRangePattern(input, lower, upper, exclusive, reason);
    }

    private static BoundExpressionReason CheckOperand(DiagnosticBag diagnostics, TypeSymbol input,
        ExpressionSyntax syntax, BoundExpression value)
    {
        var type = value.Type;
        if (input.TypeKind == TypeKind.Error || type?.TypeKind == TypeKind.Error)
            return BoundExpressionReason.TypeMismatch;
        if (type is null)
            return BoundExpressionReason.MissingType;
        if (SymbolEqualityComparer.Default.Equals(type.GetNonNullableType(), input))
            return BoundExpressionReason.None;

        diagnostics.ReportComparisonPatternCannotConvert(Display(type), Display(input), syntax.GetLocation());
        return BoundExpressionReason.TypeMismatch;
    }

    private static bool IsOrderable(TypeSymbol type)
        => type.TypeKind == TypeKind.Enum || type.SpecialType is
            SpecialType.System_SByte or SpecialType.System_Byte or SpecialType.System_Int16 or SpecialType.System_UInt16 or
            SpecialType.System_Int32 or SpecialType.System_UInt32 or SpecialType.System_Int64 or SpecialType.System_UInt64 or
            SpecialType.System_Single or SpecialType.System_Double or SpecialType.System_Char;

    private static string Display(TypeSymbol type)
        => type.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat);
}
