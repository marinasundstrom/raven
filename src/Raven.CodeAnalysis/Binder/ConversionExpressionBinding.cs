using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface ConversionExpressionServices
{
    TypeSymbol? Expected(ExpressionSyntax syntax);
    TypeSymbol? ReturnTarget { get; }
    TypeSymbol Resolve(TypeSyntax syntax);
    BoundExpression Operand(ExpressionSyntax syntax, TypeSymbol? target = null);
    BoundExpression ConvertMethodGroup(BoundMethodGroupExpression group, TypeSymbol target, ExpressionSyntax syntax);
    bool RejectUnprovenRange(BoundExpression expression, TypeSymbol targetType, Conversion conversion, SyntaxNode? site);
    void MissingSignature(BoundMethodGroupExpression group, ExpressionSyntax syntax);
    void Mismatch(TypeSymbol source, TypeSymbol target, Location location);
}

internal static class ConversionExpressionBinding
{
    internal static CastExpressionSyntax? MethodReferenceCast(SyntaxNode node)
    {
        if (node is not (SimpleNameSyntax or MemberAccessExpressionSyntax))
            return null;
        while (node.Parent is ParenthesizedExpressionSyntax parent)
            node = parent;
        return node.Parent is CastExpressionSyntax cast && cast.Expression.Span == node.Span ? cast : null;
    }

    internal static BoundExpression Parenthesized(ConversionExpressionServices host, ParenthesizedExpressionSyntax syntax)
    {
        var operand = host.Operand(syntax.Expression, host.Expected(syntax));
        return operand is BoundErrorExpression ? operand : new BoundParenthesizedExpression(operand);
    }

    internal static BoundExpression Cast(ConversionExpressionServices host, Compilation compilation,
        DiagnosticBag diagnostics, CastExpressionSyntax syntax)
    {
        var operand = host.Operand(syntax.Expression);
        var target = host.Resolve(syntax.Type);
        // Method groups carry a placeholder type until a callable signature selects an overload.
        if (MethodGroup(operand) is { } group)
        {
            if (target.ContainsErrorType())
                return compilation.BoundNodeFactory.ErrorExpression(target, reason: BoundExpressionReason.NotFound);

            var converted = host.ConvertMethodGroup(group, target, syntax.Expression);
            return converted is BoundMethodGroupExpression
                ? MissingSignature(host, group, target, syntax.Expression)
                : converted;
        }

        if (ArgumentDiagnostics.HasExpressionErrors(operand))
            return operand;
        if (target.ContainsErrorType())
            return compilation.BoundNodeFactory.ErrorExpression(target, reason: BoundExpressionReason.NotFound);

        if (operand.Type is not { } source)
            return compilation.BoundNodeFactory.ErrorExpression(target, reason: BoundExpressionReason.TypeMismatch);
        var isChecked = CheckedBinding.IsCheckedContext(syntax);
        var conversion = isChecked
            ? compilation.ClassifyCheckedConversion(source, target)
            : compilation.ClassifyConversion(source, target);
        if (isChecked && (conversion.IsLifted || conversion.IsPointer ||
            source is NullableTypeSymbol || target is NullableTypeSymbol))
        {
            diagnostics.ReportCheckedExpressionOperationNotSupported("nullable or pointer conversion", syntax.GetLocation());
            return compilation.BoundNodeFactory.ErrorExpression(target, reason: BoundExpressionReason.UnsupportedOperation);
        }
        if (!conversion.Exists)
        {
            host.Mismatch(source, target, syntax.GetLocation());
            return new BoundErrorExpression(target, null, BoundExpressionReason.TypeMismatch);
        }

        if (conversion.IsImplicit && (conversion.IsIdentity ||
            !conversion.IsUserDefined && HasMatchingCastContext(host, syntax, target)))
        {
            diagnostics.ReportRedundantExplicitCast(
                source.ToDisplayStringForDiagnostics(SymbolDisplayFormat.MinimallyQualifiedFormat),
                target.ToDisplayStringForDiagnostics(SymbolDisplayFormat.MinimallyQualifiedFormat),
                syntax.GetLocation());
        }

        if (host.RejectUnprovenRange(operand, target, conversion, syntax.Expression))
            return compilation.BoundNodeFactory.ErrorExpression(target, reason: BoundExpressionReason.TypeMismatch);
        return new BoundConversionExpression(operand, target, conversion, isChecked: isChecked);
    }

    internal static BoundExpression As(ConversionExpressionServices host, Compilation compilation, AsExpressionSyntax syntax)
    {
        var operand = host.Operand(syntax.Expression);
        var target = host.Resolve(syntax.Type);
        if (MethodGroup(operand) is { } group)
            return MissingSignature(host, group, target.GetNullableType(), syntax.Expression);

        if (ArgumentDiagnostics.HasExpressionErrors(operand))
            return operand;

        var result = target.GetNullableType();
        if (target.ContainsErrorType())
            return compilation.BoundNodeFactory.ErrorExpression(result, reason: BoundExpressionReason.NotFound);

        if (operand.Type is not { } source)
            return compilation.BoundNodeFactory.ErrorExpression(result, reason: BoundExpressionReason.TypeMismatch);
        if (!source.IsValueType && !target.IsValueType)
        {
            // Null converts to the nullable result. Typed references test the underlying types.
            var conversion = source.TypeKind == TypeKind.Null
                ? compilation.ClassifyConversion(source, result)
                : compilation.ClassifyConversion(source.GetNonNullableType(), target.GetNonNullableType());
            if (conversion.Exists && !conversion.IsNumeric && !conversion.IsUserDefined)
                return new BoundAsExpression(operand, result, conversion);
        }

        host.Mismatch(source, target, syntax.GetLocation());
        return new BoundErrorExpression(result, null, BoundExpressionReason.TypeMismatch);
    }

    private static BoundErrorExpression MissingSignature(ConversionExpressionServices host,
        BoundMethodGroupExpression group, TypeSymbol result, ExpressionSyntax syntax)
    {
        host.MissingSignature(group, syntax);
        return new BoundErrorExpression(result, null, BoundExpressionReason.TypeMismatch);
    }

    private static BoundMethodGroupExpression? MethodGroup(BoundExpression operand)
    {
        while (operand is BoundParenthesizedExpression parenthesized)
            operand = parenthesized.Expression;
        return operand as BoundMethodGroupExpression;
    }

    private static bool HasMatchingCastContext(ConversionExpressionServices host, CastExpressionSyntax cast, TypeSymbol targetType)
    {
        // Removing a widening cast can change inference, overload resolution or
        // arithmetic before the outer conversion. Only cross parentheses.
        ExpressionSyntax value = cast;
        while (value.Parent is ParenthesizedExpressionSyntax parent)
            value = parent;

        if (value.Parent is EqualsValueClauseSyntax { Parent: VariableDeclaratorSyntax { TypeAnnotation: not null } })
            return SymbolEqualityComparer.Default.Equals(host.Expected(cast), targetType);

        if (value.Parent is not (ReturnStatementSyntax or ArrowExpressionClauseSyntax))
            return false;

        // An inferred return type may itself come from this cast.
        for (var owner = value.Parent.Parent; owner is not null; owner = owner.Parent)
        {
            if (owner is FunctionExpressionSyntax)
                return false;
            if (owner is FunctionStatementSyntax or MethodDeclarationSyntax)
                return owner is (FunctionStatementSyntax { ReturnType: not null } or MethodDeclarationSyntax { ReturnType: not null }) &&
                    SymbolEqualityComparer.Default.Equals(host.ReturnTarget, targetType);
        }

        return false;
    }
}
