using System;
using System.Collections.Generic;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface UnionDisplayServices : SynthesizedExpressionServices
{
    NamedTypeSymbol StringMemberProvider { get; }

    MethodSymbol ResolveStringConcat(BoundExpression left, BoundExpression right);
}

internal static partial class SynthesizedMethodBodyFactory
{
    internal static BoundExpression FormatUnionValue(UnionDisplayServices services, MethodSymbol method, BoundExpression value, TypeSymbol? declaredType = null)
    {
        var containingType = GetInvocationContainingType(method);
        var helper = containingType
            .GetMembers(SynthesizedUnionMethodNames.FormatValueHelper)
            .OfType<MethodSymbol>()
            .First(static candidate => candidate.IsStatic &&
                                candidate.Parameters.Length == 1 &&
                                candidate.Parameters[0].Type.SpecialType == SpecialType.System_Object &&
                                candidate.ReturnType.SpecialType == SpecialType.System_String);
        var payloadType = declaredType ?? value.Type ?? throw new InvalidOperationException("Union display requires a typed payload.");
        var displayType = payloadType.GetNonNullableType();
        var objectType = services.GetSpecialType(SpecialType.System_Object)!;
        var formatted = new BoundInvocationExpression(
            helper,
            [
                CreateConversion(services, value, objectType)
            ]);

        if (displayType.TypeKind != TypeKind.Enum)
            return formatted;

        return ConcatSequence(
            services,
            [
                CreateStringLiteral(services, displayType.Name),
                CreateStringLiteral(services, "."),
                formatted
            ]);
    }

    internal static BoundBlockStatement CreateReflectionFreeUnionFormatValueHelperBody(UnionDisplayServices services, MethodSymbol method)
    {
        var valueAccess = new BoundParameterAccess(method.Parameters[0]);
        var stringType = services.GetSpecialType(SpecialType.System_String)!;
        var charType = services.GetSpecialType(SpecialType.System_Char)!;
        var boolType = services.GetSpecialType(SpecialType.System_Boolean)!;
        var asText = CreateObjectToStringInvocation(services, valueAccess);
        var isString = new BoundIsPatternExpression(
            valueAccess,
            new BoundDeclarationPattern(stringType, new BoundDiscardDesignator(stringType)),
            boolType);
        var isChar = new BoundIsPatternExpression(
            valueAccess,
            new BoundDeclarationPattern(charType, new BoundDiscardDesignator(charType)),
            boolType);

        return new BoundBlockStatement([
            new BoundIfStatement(
                CreateBinaryExpression(
                    services,
                    SyntaxKind.EqualsEqualsToken,
                    valueAccess,
                    CreateNullLiteral(services)),
                new BoundReturnStatement(CreateStringLiteral(services, "null"))),
            new BoundIfStatement(
                isString,
                new BoundReturnStatement(CreateQuotedStringValue(
                    services,
                    CreateConversion(services, valueAccess, stringType),
                    quote: "\""))),
            new BoundIfStatement(
                isChar,
                new BoundReturnStatement(CreateQuotedStringValue(
                    services,
                    asText,
                    quote: "'"))),
            new BoundReturnStatement(asText)
        ]);
    }

    private static BoundExpression CreateObjectToStringInvocation(UnionDisplayServices services, BoundExpression receiver)
    {
        var objectToString = services.GetSpecialType(SpecialType.System_Object)!
            .GetMembers(nameof(object.ToString))
            .OfType<MethodSymbol>()
            .First(static m => !m.IsStatic && !m.IsGenericMethod && m.Parameters.IsEmpty && m.ReturnType.GetNonNullableType().SpecialType == SpecialType.System_String);

        return new BoundInvocationExpression(objectToString, Array.Empty<BoundExpression>(), receiver);
    }

    internal static BoundExpression CreateQuotedStringValue(
        UnionDisplayServices services, BoundExpression value, string quote)
    {
        var replace = services.StringMemberProvider.GetMembers(nameof(string.Replace))
            .OfType<MethodSymbol>()
            .FirstOrDefault(static method => !method.IsStatic && !method.IsGenericMethod &&
                method.ReturnType.GetNonNullableType().SpecialType == SpecialType.System_String &&
                method.Parameters.Length == 2 &&
                method.Parameters.All(static parameter => parameter.Type.GetNonNullableType().SpecialType == SpecialType.System_String));
        var delimiter = CreateStringLiteral(services, quote);
        if (replace is not null)
        {
            var escaped = new BoundInvocationExpression(replace,
                [CreateStringLiteral(services, "\\"), CreateStringLiteral(services, "\\\\")], value);
            value = new BoundInvocationExpression(replace,
                [delimiter, CreateStringLiteral(services, "\\" + quote)], escaped);
        }

        return ConcatSequence(services, [delimiter, value, delimiter]);
    }

    internal static BoundExpression ConcatSequence(UnionDisplayServices services, IReadOnlyList<BoundExpression> expressions)
    {
        if (expressions.Count == 0)
            return CreateStringLiteral(services, string.Empty);

        var current = expressions[0];
        for (var index = 1; index < expressions.Count; index++)
            current = CreateStringConcat(services, current, expressions[index]);

        return current;
    }

    private static BoundExpression CreateStringConcat(UnionDisplayServices services, BoundExpression left, BoundExpression right)
        => new BoundInvocationExpression(services.ResolveStringConcat(left, right), [left, right]);
}
