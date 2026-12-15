using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface TruthOperatorServices : UserDefinedOperatorServices
{
    TypeSymbol BooleanType { get; }
    Conversion Classify(TypeSymbol source, TypeSymbol target);
    BoundExpression Apply(BoundExpression value, TypeSymbol target, Conversion conversion, SyntaxNode syntax);
    BoundExpression InvalidCondition(TypeSymbol source, TypeSymbol target, Location location);
    BoundExpression InvalidLogical(SyntaxKind kind, BoundExpression left, BoundExpression right, Location? location);
}

internal static class TruthOperatorBinding
{
    internal static BoundExpression Condition(TruthOperatorServices host, BoundExpression condition, SyntaxNode syntax)
    {
        var source = condition.Type ?? host.ErrorType;
        var target = host.BooleanType;
        var conversion = host.Classify(source, target);
        if (conversion.Exists && conversion.IsImplicit)
            return host.Apply(condition, target, conversion, syntax);

        var location = syntax.GetLocation();
        var truth = UserDefinedOperatorBinding.Bind(host, SyntaxKind.TrueKeyword, condition, null, location,
            syntax as ExpressionSyntax, null, syntax);
        if (truth is BoundErrorExpression || truth?.Type?.SpecialType == SpecialType.System_Boolean)
            return truth;

        return host.InvalidCondition(source, target, location);
    }

    internal static BoundExpression Logical(TruthOperatorServices host, SyntaxKind kind, BoundExpression left,
        BoundExpression right, Location? location, ExpressionSyntax? leftSyntax, ExpressionSyntax? rightSyntax, SyntaxNode? syntax)
    {
        var isAnd = kind is SyntaxKind.AmpersandAmpersandToken or SyntaxKind.AndToken;
        var binary = UserDefinedOperatorBinding.Bind(host, isAnd ? SyntaxKind.AmpersandToken : SyntaxKind.BarToken,
            left, right, location, leftSyntax, rightSyntax, syntax);
        if (binary is BoundErrorExpression)
            return binary;
        if (binary is not BoundInvocationExpression invocation || !HasMatchingSignature(invocation.Method))
            return host.InvalidLogical(kind, left, right, location);

        var local = host.Temporary("logicalLeft", invocation.Method.ReturnType, syntax ?? leftSyntax);
        var access = new BoundLocalAccess(local);
        var whenTrue = UserDefinedOperatorBinding.Bind(host, SyntaxKind.TrueKeyword, access, null, location, leftSyntax, null, syntax);
        if (whenTrue is null)
            return host.InvalidLogical(kind, left, right, location);
        var whenFalse = UserDefinedOperatorBinding.Bind(host, SyntaxKind.FalseKeyword, access, null, location, leftSyntax, null, syntax);
        if (whenFalse is null || whenTrue.Type?.SpecialType != SpecialType.System_Boolean ||
            whenFalse.Type?.SpecialType != SpecialType.System_Boolean)
            return host.InvalidLogical(kind, left, right, location);

        // Both truth operators must exist, but only one runs. Keep the right operand inside the other branch.
        var arguments = invocation.Arguments as BoundExpression[] ?? invocation.Arguments.ToArray();
        var combine = new BoundInvocationExpression(invocation.Method, [access, arguments[1]], invocation.Receiver);
        var result = new BoundIfExpression(isAnd ? whenFalse : whenTrue, access, combine);
        return new BoundBlockExpression([
            new BoundLocalDeclarationStatement([new BoundVariableDeclarator(local, arguments[0])]),
            new BoundExpressionStatement(result)], host.UnitType);
    }

    private static bool HasMatchingSignature(MethodSymbol method)
    {
        var parameters = method.Parameters;
        var result = method.ReturnType;
        return parameters.Length == 2 &&
            SymbolEqualityComparer.Default.Equals(parameters[0].Type, result) &&
            SymbolEqualityComparer.Default.Equals(parameters[1].Type, result);
    }
}
