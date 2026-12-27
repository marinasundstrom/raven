using System;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal static class PatternTypeFacts
{
    internal static bool IsNullConstantPattern(BoundConstantPattern pattern)
        => pattern.LiteralType is null &&
           (pattern.Expression is null && pattern.ConstantValue is null ||
            pattern.Expression is not null && IsNullConstantExpression(pattern.Expression));

    private static bool IsNullConstantExpression(BoundExpression expression)
        => expression is BoundTypeExpression { Type: NullTypeSymbol }
            or BoundLiteralExpression { Kind: BoundLiteralExpressionKind.NullLiteral };

    internal static bool RequiresValueTypeHandling(TypeSymbol typeSymbol)
    {
        // An annotated generic parameter still has the runtime representation of
        // that parameter; T? on an unconstrained T is not a reference-type slot.
        if (typeSymbol.GetNullableAbiProjection() == NullableAbiProjection.AnnotatedUnderlyingType)
            typeSymbol = typeSymbol.GetNonNullableType();

        return typeSymbol.IsValueType || typeSymbol is TypeParameterSymbol { IsReferenceType: false };
    }

    internal static bool ClrTypesMatch(Type? left, Type? right)
    {
        if (left == right)
            return true;

        if (left is null || right is null)
            return false;

        if (left.IsArray || right.IsArray)
        {
            if (!RuntimeMethodSignature.SameArrayShape(left, right))
                return false;
            return ClrTypesMatch(left.GetElementType(), right.GetElementType());
        }

        if (left.IsByRef != right.IsByRef || left.IsPointer != right.IsPointer)
            return false;
        if (left.IsByRef || left.IsPointer)
            return ClrTypesMatch(left.GetElementType(), right.GetElementType());

        if (left.IsGenericType || right.IsGenericType)
        {
            if (!left.IsGenericType || !right.IsGenericType)
                return false;

            var leftDefinition = left.GetGenericTypeDefinition();
            var rightDefinition = right.GetGenericTypeDefinition();
            if (!ReferenceEquals(leftDefinition, rightDefinition) && leftDefinition != rightDefinition)
                return false;

            var leftArgs = left.GetGenericArguments();
            var rightArgs = right.GetGenericArguments();
            if (leftArgs.Length != rightArgs.Length)
                return false;

            for (var i = 0; i < leftArgs.Length; i++)
            {
                if (!ClrTypesMatch(leftArgs[i], rightArgs[i]))
                    return false;
            }

            return true;
        }

        if (left.IsGenericParameter || right.IsGenericParameter)
        {
            if (!left.IsGenericParameter || !right.IsGenericParameter)
                return false;
            return left.GenericParameterPosition == right.GenericParameterPosition &&
                   string.Equals(left.Name, right.Name, StringComparison.Ordinal);
        }

        return string.Equals(left.FullName, right.FullName, StringComparison.Ordinal) &&
               Equals(left.Assembly, right.Assembly);
    }
}
