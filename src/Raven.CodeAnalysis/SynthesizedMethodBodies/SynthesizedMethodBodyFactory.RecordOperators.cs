using System;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface SynthesizedExpressionServices : BinaryOperatorServices
{
    TypeSymbol NullTypeSymbol { get; }
}

internal static partial class SynthesizedMethodBodyFactory
{
    internal static BoundBlockStatement CreateRecordEqualityOperatorBody(
        SynthesizedExpressionServices services, MethodSymbol method, SourceNamedTypeSymbol recordType)
    {
        var owner = method.ContainingType ?? throw new InvalidOperationException("Record equality requires a containing type.");
        var left = new BoundParameterAccess(method.Parameters[0]);
        var right = new BoundParameterAccess(method.Parameters[1]);
        var result = new BoundReturnStatement(CreateRecordTypedEqualsInvocation(services, owner, left, right));
        if (recordType.IsValueType)
            return new BoundBlockStatement([result]);

        var referenceEquals = ResolveReferenceEquals(services);
        return new BoundBlockStatement([
            CreateReferenceGuard(services, referenceEquals, left, right, true),
            CreateReferenceGuard(services, referenceEquals, left, CreateNullLiteral(services), false),
            result
        ]);
    }

    internal static BoundBlockStatement CreateRecordInequalityOperatorBody(OperatorTypeProvider services, MethodSymbol method)
    {
        var owner = method.ContainingType ?? throw new InvalidOperationException("Record inequality requires a containing type.");
        var left = method.Parameters[0];
        var right = method.Parameters[1];
        var equal = ResolveMethod(owner, "op_Equality", [left.Type, right.Type], isStatic: true);
        var call = new BoundInvocationExpression(equal, [new BoundParameterAccess(left), new BoundParameterAccess(right)]);
        if (!BoundUnaryOperator.TryLookup(services, SyntaxKind.ExclamationToken, equal.ReturnType, out var op))
            throw new InvalidOperationException("Failed to bind synthesized unary operator '!'.");

        return new BoundBlockStatement([new BoundReturnStatement(new BoundUnaryExpression(op, call))]);
    }

    private static BoundExpression CreateRecordTypedEqualsInvocation(
        BinaryOperatorServices services, NamedTypeSymbol type, BoundExpression left, BoundExpression right)
    {
        var equals = ResolveInstanceMethod(type, "Equals", [type]);
        return new BoundInvocationExpression(equals, [CreateConversion(services, right, equals.Parameters[0].Type)],
            left, requiresReceiverAddress: type.IsValueType);
    }

    private static MethodSymbol ResolveReferenceEquals(OperatorTypeProvider services)
    {
        var objectType = services.GetSpecialType(SpecialType.System_Object);
        return ResolveMethod(objectType, "ReferenceEquals", [objectType, objectType], isStatic: true);
    }

    private static BoundIfStatement CreateReferenceGuard(OperatorTypeProvider services, MethodSymbol referenceEquals,
        BoundExpression left, BoundExpression right, bool result)
        => new(new BoundInvocationExpression(referenceEquals, [left, right]),
            new BoundReturnStatement(CreateBoolLiteral(services, result)));

    private static BoundLiteralExpression CreateBoolLiteral(OperatorTypeProvider services, bool value)
        => new(value ? BoundLiteralExpressionKind.TrueLiteral : BoundLiteralExpressionKind.FalseLiteral,
            value, services.GetSpecialType(SpecialType.System_Boolean));

    private static BoundLiteralExpression CreateNullLiteral(SynthesizedExpressionServices services)
        => new(BoundLiteralExpressionKind.NullLiteral, null!, services.NullTypeSymbol);
}
