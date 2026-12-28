using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface BinaryExpressionServices : TruthOperatorServices
{
    Compilation Compilation { get; }
    DiagnosticBag Diagnostics { get; }
    bool UnsafeEnabled { get; }
    bool HasErrors(BoundExpression expression);
    TypeSymbol? Expected(InfixOperatorExpressionSyntax syntax);
    BoundExpression Operand(ExpressionSyntax syntax, TypeSymbol? target);
    BoundExpression Pipe(BoundExpression left, InfixOperatorExpressionSyntax syntax);
    BoundExpression? Concat(BoundExpression left, BoundExpression right, SyntaxNode? syntax);
    bool Constant(BoundExpression operand, ExpressionSyntax? syntax, out object? value);
    Conversion StandardConversion(BoundExpression operand, TypeSymbol type);
}

internal static class BinaryExpressionBinding
{
    internal static BoundExpression Bind(BinaryExpressionServices host, InfixOperatorExpressionSyntax syntax)
    {
        var target = host.Expected(syntax);
        var left = Operand(host, syntax.Left, target);
        var token = syntax.OperatorToken;
        if (token.Kind == SyntaxKind.PipeToken)
            return host.Pipe(left, syntax);

        var right = Operand(host, syntax.Right, target);
        return Resolve(host, token.Kind, left, right, token.GetLocation(), syntax.Left, syntax.Right, syntax);
    }

    private static BoundExpression Operand(BinaryExpressionServices host, ExpressionSyntax syntax, TypeSymbol? target)
    {
        if (target is not null && (NeedsTarget(syntax) || target.TypeKind == TypeKind.Enum && IsBitwise(syntax)))
            return host.Operand(syntax, target);
        return host.Operand(syntax, null);
    }

    internal static bool NeedsTarget(ExpressionSyntax syntax)
        => syntax is MemberBindingExpressionSyntax or InvocationExpressionSyntax { Expression: MemberBindingExpressionSyntax };

    private static bool IsBitwise(ExpressionSyntax syntax)
    {
        while (syntax is ParenthesizedExpressionSyntax group)
            syntax = group.Expression;
        return syntax is InfixOperatorExpressionSyntax binary &&
            binary.OperatorToken.Kind is SyntaxKind.AmpersandToken or SyntaxKind.BarToken or SyntaxKind.CaretToken;
    }

    internal static BoundExpression Resolve(BinaryExpressionServices host, SyntaxKind kind, BoundExpression left,
        BoundExpression right, Location location, ExpressionSyntax? leftSyntax, ExpressionSyntax? rightSyntax, SyntaxNode? syntax)
    {
        if (host.HasErrors(left) || host.HasErrors(right) || left.Type is not { } leftType || right.Type is not { } rightType)
            return new BoundErrorExpression(host.ErrorType, reason: BoundExpressionReason.ArgumentBindingFailed);

        if (kind is SyntaxKind.PlusToken or SyntaxKind.MinusToken &&
            (leftType is PointerTypeSymbol || rightType is PointerTypeSymbol) && !host.UnsafeEnabled)
        {
            host.Diagnostics.ReportPointerOperationRequiresUnsafe(location);
            return new BoundErrorExpression(host.ErrorType, reason: BoundExpressionReason.UnsupportedOperation);
        }

        var leftScalar = leftType.UnwrapLiteralType() ?? leftType;
        var rightScalar = rightType.UnwrapLiteralType() ?? rightType;
        if (kind == SyntaxKind.PlusToken)
        {
            if (left is BoundCollectionExpression first && right is BoundCollectionExpression second &&
                ByteArray(leftType) && ByteArray(rightType) &&
                !first.Elements.Any(static e => e is BoundSpreadElement) &&
                !second.Elements.Any(static e => e is BoundSpreadElement))
                return new BoundCollectionExpression(leftType, first.Elements.Concat(second.Elements).ToImmutableArray());

            if (leftScalar.SpecialType == SpecialType.System_String || rightScalar.SpecialType == SpecialType.System_String)
            {
                if (Concatenate(host, left, right, syntax) is { } concatenated)
                    return concatenated;
            }
        }

        if (!CompoundOperatorBinding.IsShift(kind))
        {
            if (Promote(host, left, leftScalar.SpecialType, rightScalar, leftSyntax) is { } promotedLeft)
            {
                left = promotedLeft;
                leftType = rightScalar;
            }
            else if (Promote(host, right, rightScalar.SpecialType, leftScalar, rightSyntax) is { } promotedRight)
            {
                right = promotedRight;
                rightType = leftScalar;
            }
        }

        // Primitive operators take precedence over static abstract generic math members.
        var primitive = leftScalar.SpecialType != SpecialType.None && rightScalar.SpecialType != SpecialType.None;
        var compilation = host.Compilation;
        if (primitive && BoundBinaryOperator.TryLookup(compilation, kind, leftType, rightType, out var predefined))
            return new BoundBinaryExpression(left, CheckedBinding.Binary(predefined, syntax ?? leftSyntax), right);

        if (kind is SyntaxKind.AmpersandAmpersandToken or SyntaxKind.AndToken or SyntaxKind.BarBarToken or SyntaxKind.OrToken)
            return TruthOperatorBinding.Logical(host, kind, left, right, location, leftSyntax, rightSyntax, syntax);

        if (UserDefinedOperatorBinding.Bind(host, kind, left, right, location, leftSyntax, rightSyntax, syntax) is { } custom)
            return custom;

        if (!primitive && BoundBinaryOperator.TryLookup(compilation, kind, leftType, rightType, out var op))
            return new BoundBinaryExpression(left, CheckedBinding.Binary(op, syntax ?? leftSyntax), right);

        // Only standard conversions can supply the other enum operand, including integer constant zero.
        if (leftType.TypeKind == TypeKind.Enum &&
            BoundBinaryOperator.TryCreateEnumLikeOperator(compilation, kind, leftType, leftType, out var rightEnum))
        {
            var conversion = host.StandardConversion(right, leftType);
            if (conversion.IsImplicit)
                return new BoundBinaryExpression(left, rightEnum, new BoundConversionExpression(right, leftType, conversion));
        }
        if (rightType.TypeKind == TypeKind.Enum &&
            BoundBinaryOperator.TryCreateEnumLikeOperator(compilation, kind, rightType, rightType, out var leftEnum))
        {
            var conversion = host.StandardConversion(left, rightType);
            if (conversion.IsImplicit)
                return new BoundBinaryExpression(new BoundConversionExpression(left, rightType, conversion), leftEnum, right);
        }

        if (BoundBinaryOperator.TryCreateEnumLikeOperator(compilation, kind, leftType, rightType, out var equivalent))
            return new BoundBinaryExpression(left, equivalent, right);

        host.Diagnostics.ReportOperatorCannotBeAppliedToOperandsOfTypes(
            OperatorFacts.GetDisplayText(kind),
            leftType.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat),
            rightType.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat), location);
        return new BoundErrorExpression(host.ErrorType, reason: BoundExpressionReason.NotFound);
    }

    private static BoundExpression? Promote(BinaryExpressionServices host, BoundExpression operand, SpecialType source,
        TypeSymbol destination, ExpressionSyntax? syntax)
    {
        var target = destination.SpecialType;
        if (!(target is SpecialType.System_UInt32 or SpecialType.System_UIntPtr && source == SpecialType.System_Int32 ||
              target == SpecialType.System_UInt64 && source is SpecialType.System_Int32 or SpecialType.System_Int64))
            return null;

        if (!host.Constant(operand, syntax, out var constant))
            return null;

        var fits = source == SpecialType.System_Int32
            ? NumericConversion.FitsInt32Constant(constant, target)
            : ConstantValueEvaluator.TryConvert(destination, constant, out _);
        return fits ? new BoundConversionExpression(operand, destination, new Conversion(isImplicit: true, isNumeric: true)) : null;
    }

    private static bool ByteArray(TypeSymbol type)
        => type is ArrayTypeSymbol { IsSZArray: true } array && array.ElementType.UnwrapLiteralType()?.SpecialType == SpecialType.System_Byte;

    private static BoundExpression? Concatenate(BinaryExpressionServices host, BoundExpression left, BoundExpression right, SyntaxNode? syntax)
    {
        if (left is BoundLiteralExpression first && right is BoundLiteralExpression second)
        {
            var value = (first.Value?.ToString() ?? string.Empty) + (second.Value?.ToString() ?? string.Empty);
            return new BoundLiteralExpression(BoundLiteralExpressionKind.StringLiteral, value,
                host.Compilation.GetSpecialType(SpecialType.System_String));
        }
        return FoldStrings(host, left, right) ?? host.Concat(left, right, syntax);
    }

    internal static BoundLiteralExpression? FoldStrings(BinaryExpressionServices host, BoundExpression left, BoundExpression right)
    {
        if (StringConstant(left) is not { } prefix || StringConstant(right) is not { } suffix)
            return null;
        return new BoundLiteralExpression(BoundLiteralExpressionKind.StringLiteral, prefix + suffix,
            host.Compilation.GetSpecialType(SpecialType.System_String));
    }

    private static string? StringConstant(BoundExpression expression) => expression switch
    {
        BoundLiteralExpression literal => literal.Value as string,
        BoundLocalAccess { Local.IsConst: true } local => local.Local.ConstantValue as string,
        BoundFieldAccess { Field.IsConst: true } field => field.Field.GetConstantValue() as string,
        BoundMemberAccessExpression { Member: FieldSymbol { IsConst: true } member } => member.GetConstantValue() as string,
        BoundParenthesizedExpression group => StringConstant(group.Expression),
        BoundConversionExpression { IsIdentity: true } conversion => StringConstant(conversion.Expression),
        _ => null
    };
}
