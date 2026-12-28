using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface UserDefinedOperatorServices : OperatorCandidateServices
{
    TypeSymbol ErrorType { get; }
    TypeSymbol UnitType { get; }
    OverloadResolutionResult Resolve(ImmutableArray<MethodSymbol> methods, BoundArgument[] arguments, SyntaxNode? syntax);
    BoundExpression Ambiguous(SyntaxKind kind, ImmutableArray<MethodSymbol> candidates, Location? location);
    BoundExpression[] Convert(MethodSymbol method, BoundArgument[] arguments, SyntaxNode? syntax, Location? location);
    LocalSymbol Temporary(string name, TypeSymbol type, SyntaxNode? syntax);
    BoundExpression HasValue(BoundExpression value);
    BoundLiteralExpression Boolean(bool value);
}

internal static class UserDefinedOperatorBinding
{
    internal static BoundExpression? Bind(UserDefinedOperatorServices host, SyntaxKind kind, BoundExpression left,
        BoundExpression? right, Location? location, ExpressionSyntax? leftSyntax, ExpressionSyntax? rightSyntax, SyntaxNode? syntax)
    {
        if (!OperatorFacts.TryGetUserDefinedOperatorInfo(kind, right is null ? 1 : 2, out var info))
            return null;

        var name = info.MetadataName;
        var leftType = OperandType(host, left);
        var rightType = right is null ? leftType : OperandType(host, right);
        if (right is not null && kind is SyntaxKind.EqualsEqualsToken or SyntaxKind.NotEqualsToken &&
            Lift(host, kind, name, left, right, leftType, rightType, location, leftSyntax, rightSyntax, syntax) is { } lifted)
            return lifted;

        var methods = OperatorCandidateLookup.Find(host, name, leftType, rightType, location);
        if (methods.IsDefaultOrEmpty)
            return null;

        var first = new BoundArgument(left, RefKind.None, null, leftSyntax);
        BoundArgument[] arguments = right is null ? [first] : [first, new BoundArgument(right, RefKind.None, null, rightSyntax)];
        var preferred = CheckedBinding.IsCheckedContext(syntax ?? leftSyntax) &&
            OperatorFacts.GetCheckedMetadataName(name) is { } checkedName
            ? OperatorCandidateLookup.Find(host, checkedName, leftType, rightType, location)
            : ImmutableArray<MethodSymbol>.Empty;
        return Invoke(host, kind, methods, preferred, arguments, leftType, rightType, location, syntax);
    }

    private static TypeSymbol OperandType(UserDefinedOperatorServices host, BoundExpression operand)
    {
        var type = operand.Type ?? host.ErrorType;
        return type.UnwrapLiteralType() ?? type;
    }

    private static BoundExpression? Invoke(UserDefinedOperatorServices host, SyntaxKind kind,
        ImmutableArray<MethodSymbol> methods, ImmutableArray<MethodSymbol> preferred, BoundArgument[] arguments,
        TypeSymbol leftType, TypeSymbol rightType, Location? location, SyntaxNode? syntax)
    {
        var resolution = host.Resolve(preferred.IsDefaultOrEmpty ? methods : preferred, arguments, syntax);
        if (!preferred.IsDefaultOrEmpty && !resolution.Success && !resolution.IsAmbiguous)
            resolution = host.Resolve(methods, arguments, syntax);

        if (resolution.IsAmbiguous)
            return host.Ambiguous(kind, resolution.AmbiguousCandidates, location);
        if (resolution.Method is not { } method)
            return null;

        var converted = host.Convert(method, arguments, syntax, location);
        var receiver = method.IsStatic && method.IsAbstract && method.ContainingType?.TypeKind == TypeKind.Interface
            ? new BoundTypeExpression(leftType is TypeParameterSymbol ? leftType : rightType)
            : null;
        return new BoundInvocationExpression(method, converted, receiver);
    }

    private static TypeSymbol? Underlying(TypeSymbol type) =>
        type is NullableTypeSymbol { UnderlyingType.IsValueType: true } nullable ? nullable.UnderlyingType : null;

    private static bool AcceptsNullable(MethodSymbol method)
    {
        var parameters = method.Parameters;
        return parameters.Length == 2 && (Underlying(parameters[0].Type) is not null ||
            Underlying(parameters[1].Type) is not null);
    }

    private static BoundExpression? Lift(UserDefinedOperatorServices host, SyntaxKind kind, string name,
        BoundExpression left, BoundExpression right, TypeSymbol leftType, TypeSymbol rightType,
        Location? location, ExpressionSyntax? leftSyntax, ExpressionSyntax? rightSyntax, SyntaxNode? syntax)
    {
        var leftValue = Underlying(leftType);
        var rightValue = Underlying(rightType);
        if (leftValue is null && rightValue is null)
            return null;

        var first = leftValue ?? leftType;
        var second = rightValue ?? rightType;
        var methods = OperatorCandidateLookup.Find(host, name, first, second, location);
        if (methods.IsDefaultOrEmpty)
            return null;

        // An explicitly nullable operator must see the original operands, including null.
        var liftable = methods.RemoveAll(AcceptsNullable);
        if (liftable.Length != methods.Length)
        {
            BoundArgument[] original = [
                new(left, RefKind.None, null, leftSyntax),
                new(right, RefKind.None, null, rightSyntax)
            ];
            if (Invoke(host, kind, methods, [], original, leftType, rightType, location, syntax) is { } direct)
                return direct;
            if (liftable.IsDefaultOrEmpty)
                return null;
        }

        // Both operands run, in source order, before either null test.
        var a = new BoundLocalAccess(host.Temporary("equalityLeft", leftType, leftSyntax ?? syntax));
        var b = new BoundLocalAccess(host.Temporary("equalityRight", rightType, rightSyntax ?? syntax));
        BoundArgument[] arguments = [
            new(leftValue is null ? a : new BoundNullableValueExpression(a, first), RefKind.None, null, leftSyntax),
            new(rightValue is null ? b : new BoundNullableValueExpression(b, second), RefKind.None, null, rightSyntax)
        ];
        var call = Invoke(host, kind, liftable, [], arguments, first, second, location, syntax);
        if (call is not BoundInvocationExpression)
            return call;

        var unequal = kind == SyntaxKind.NotEqualsToken;
        var mismatch = host.Boolean(unequal);
        BoundExpression result;
        if (leftValue is not null && rightValue is not null)
        {
            var present = host.HasValue(b);
            result = new BoundIfExpression(host.HasValue(a), new BoundIfExpression(present, call, mismatch),
                new BoundIfExpression(present, mismatch, host.Boolean(!unequal)));
        }
        else
        {
            result = new BoundIfExpression(host.HasValue(leftValue is null ? b : a), call, mismatch);
        }

        return new BoundBlockExpression([
            new BoundLocalDeclarationStatement([new BoundVariableDeclarator(a.Local, left)]),
            new BoundLocalDeclarationStatement([new BoundVariableDeclarator(b.Local, right)]),
            new BoundExpressionStatement(result)], host.UnitType);
    }
}
