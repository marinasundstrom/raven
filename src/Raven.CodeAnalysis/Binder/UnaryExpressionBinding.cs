using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface UnaryExpressionServices : AddressServices, UserDefinedOperatorServices, CarrierOperatorServices,
    IncrementServices, MutationBindingServices
{
    Binder Scope { get; }
    BoundExpression Operand(ExpressionSyntax syntax, TypeSymbol? target = null);
    TypeSymbol? Expected(PostfixOperatorExpressionSyntax syntax);
    BoundExpression? InstanceMutation(BoundExpression operand, ExpressionSyntax syntax, SyntaxKind kind, bool returnInvocation);
}

internal static class UnaryExpressionBinding
{
    internal static BoundExpression Prefix(UnaryExpressionServices host, DiagnosticBag diagnostics, PrefixOperatorExpressionSyntax syntax)
    {
        if (syntax.Kind == SyntaxKind.AwaitExpression)
            return AwaitExpressionBinding.Bind(host.Scope, diagnostics, syntax);

        var operand = host.Operand(syntax.Expression);
        if (operand is BoundErrorExpression)
            return operand;

        return syntax.Kind switch
        {
            SyntaxKind.PreIncrementExpression or SyntaxKind.PreDecrementExpression =>
                Mutate(host, diagnostics, operand, syntax.Expression, syntax.OperatorToken, false),
            SyntaxKind.AddressOfExpression => AddressBinding.BindAddress(host, operand, syntax, diagnostics),
            SyntaxKind.FixedExpression => AddressBinding.BindFixed(host, diagnostics, operand, syntax),
            SyntaxKind.DereferenceExpression => AddressBinding.BindDereference(host, diagnostics, operand, syntax),
            _ => BindOperator(host, diagnostics, syntax, operand)
        };
    }

    private static BoundExpression BindOperator(UnaryExpressionServices host, DiagnosticBag diagnostics,
        PrefixOperatorExpressionSyntax syntax, BoundExpression operand)
    {
        var token = syntax.OperatorToken;
        var location = token.GetLocation();
        var userDefined = UserDefinedOperatorBinding.Bind(host, token.Kind, operand, null, location, syntax.Expression, null, syntax);
        if (userDefined is not null)
            return userDefined;

        var compilation = host.Scope.Compilation;
        var type = operand.Type ?? compilation.ErrorTypeSymbol;
        if (BoundUnaryOperator.TryLookup(compilation, token.Kind, type, out var op))
            return new BoundUnaryExpression(CheckedBinding.Unary(op, syntax), operand);

        diagnostics.ReportOperatorCannotBeAppliedToOperandOfType(OperatorFacts.GetDisplayText(token.Kind),
            type.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat), location);
        return host.Factory.ErrorExpression(reason: BoundExpressionReason.NotFound);
    }

    internal static BoundExpression Postfix(UnaryExpressionServices host, DiagnosticBag diagnostics, PostfixOperatorExpressionSyntax syntax)
    {
        var expression = syntax.Expression;
        var token = syntax.OperatorToken;
        TypeSymbol? target = null;
        if (token.Kind == SyntaxKind.ExclamationToken && expression is DefaultExpressionSyntax { Type: null } &&
            host.Expected(syntax) is { TypeKind: not TypeKind.Error } expected)
            target = expected.GetDefaultValueType();

        var operand = host.Operand(expression, target);
        if (operand is BoundErrorExpression)
            return operand;
        if (token.Kind != SyntaxKind.ExclamationToken)
            return Mutate(host, diagnostics, operand, expression, token, true);

        if (operand.Type is not { } type)
            return operand;
        if (type.TypeKind == TypeKind.Null && host.Expected(syntax)?.GetNonNullableType() is { IsReferenceType: true } reference)
            return Suppress(diagnostics, syntax, operand, reference);

        if (type.IsNullable)
            return Suppress(diagnostics, syntax, operand, type.GetNonNullableType());

        if (CarrierOperatorBinding.Unalias(type) is NamedTypeSymbol carrier && host.Resolve(carrier) is { } source)
            return CarrierOperatorBinding.Unwrap(host, diagnostics, syntax, operand, source);
        return operand;
    }

    private static BoundExpression Suppress(DiagnosticBag diagnostics, PostfixOperatorExpressionSyntax syntax,
        BoundExpression operand, TypeSymbol target)
    {
        diagnostics.ReportNullableSuppressionUsed(syntax.GetLocation());
        if (operand.Type is NullableTypeSymbol nullable && nullable.AbiProjection == NullableAbiProjection.NullableValueType)
            return new BoundNullableValueExpression(operand, nullable.UnderlyingType);

        return new BoundConversionExpression(operand, target,
            new Conversion(isImplicit: false, isIdentity: true, isLifted: true), isNullableSuppression: true);
    }

    private static BoundExpression Mutate(UnaryExpressionServices host, DiagnosticBag diagnostics, BoundExpression operand,
        ExpressionSyntax syntax, SyntaxToken token, bool postfix)
    {
        var binding = new IncrementBinding(host, diagnostics, syntax, token, postfix);
        var discarded = binding.IsDiscarded();
        if ((!postfix || discarded) && host.InstanceMutation(operand, syntax, token.Kind, !discarded) is { } instance)
            return instance is BoundInvocationExpression invocation ? binding.Prefix(invocation) : instance;

        return MutationBinding.Stabilize(host, binding.Bind(operand), operand, syntax);
    }
}
