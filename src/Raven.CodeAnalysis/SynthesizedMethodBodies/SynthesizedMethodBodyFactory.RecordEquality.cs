using System;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface RecordEqualityServices : SynthesizedExpressionServices
{
    NamedTypeSymbol RequireEqualityComparerDefinition();
}

internal static partial class SynthesizedMethodBodyFactory
{
    internal static BoundBlockStatement CreateRecordTypedEqualsBody(
        RecordEqualityServices services, MethodSymbol method, SourceNamedTypeSymbol recordType)
    {
        var owner = method.ContainingType ?? throw new InvalidOperationException("Record equality requires a containing type.");
        var left = new BoundSelfExpression(owner);
        var right = new BoundParameterAccess(method.Parameters[0]);
        NamedTypeSymbol? comparer = null;
        BoundExpression? current = null;
        if (GetRecordBaseMethod(method, recordType, "Equals", 1) is { } baseEquals)
        {
            var parent = owner.BaseType ?? throw new InvalidOperationException("Missing base record type.");
            current = new BoundInvocationExpression(baseEquals,
                [CreateConversion(services, right, baseEquals.Parameters[0].Type)], new BoundBaseExpression(parent));
        }
        else if (!recordType.IsValueType)
        {
            comparer = services.RequireEqualityComparerDefinition();
            current = CreateEqualityComparerEqualsInvocation(comparer, services.GetSpecialType(SpecialType.System_Type),
                CreateRecordEqualityContractAccess(owner, left), CreateRecordEqualityContractAccess(owner, right));
        }

        foreach (var storage in GetRecordStorageFields(owner, recordType))
        {
            comparer ??= services.RequireEqualityComparerDefinition();
            var equals = CreateEqualityComparerEqualsInvocation(comparer, storage.Type,
                new BoundFieldAccess(left, storage), new BoundFieldAccess(right, storage));
            current = current is null ? equals
                : CreateBinaryExpression(services, SyntaxKind.AmpersandAmpersandToken, current, equals);
        }

        var result = new BoundReturnStatement(current ?? CreateBoolLiteral(services, true));
        if (recordType.IsValueType)
            return new BoundBlockStatement([result]);

        return new BoundBlockStatement([
            CreateReferenceGuard(services, ResolveReferenceEquals(services), right, CreateNullLiteral(services), false),
            result
        ]);
    }

    internal static BoundBlockStatement CreateRecordObjectEqualsBody(
        BinaryOperatorServices services, MethodSymbol method, SourceNamedTypeSymbol recordType)
    {
        var owner = method.ContainingType ?? throw new InvalidOperationException("Record equality requires a containing type.");
        var type = GetInvocationContainingType(method);
        var other = CreateSynthesizedLocal(method, type, "other");
        var parameter = new BoundParameterAccess(method.Parameters[0]);
        var result = new BoundReturnStatement(CreateRecordTypedEqualsInvocation(services, owner,
            new BoundSelfExpression(type), new BoundLocalAccess(other)));
        if (recordType.IsValueType)
        {
            var pattern = new BoundDeclarationPattern(type, new BoundSingleVariableDesignator(other));
            var matches = new BoundIsPatternExpression(parameter, pattern, services.GetSpecialType(SpecialType.System_Boolean));
            return new BoundBlockStatement([
                new BoundIfStatement(matches, result),
                new BoundReturnStatement(CreateBoolLiteral(services, false))
            ]);
        }

        var conversion = services.ClassifyConversion(method.Parameters[0].Type, type, includeUserDefined: false);
        return new BoundBlockStatement([
            new BoundLocalDeclarationStatement([new BoundVariableDeclarator(other, new BoundAsExpression(parameter, type, conversion))]),
            result
        ]);
    }

    internal static BoundExpression CreateRecordVirtualEqualsInvocation(BinaryOperatorServices services,
        BoundExpression left, BoundExpression right)
    {
        var objectType = services.GetSpecialType(SpecialType.System_Object);
        var equals = ResolveInstanceMethod(objectType, "Equals", [objectType]);
        return new BoundInvocationExpression(equals, [CreateConversion(services, right, equals.Parameters[0].Type)],
            CreateConversion(services, left, objectType));
    }

    private static BoundExpression CreateEqualityComparerEqualsInvocation(NamedTypeSymbol definition,
        TypeSymbol valueType, BoundExpression left, BoundExpression right)
    {
        if (definition.Construct(valueType) is not NamedTypeSymbol comparer)
            throw new InvalidOperationException("Failed to construct EqualityComparer<T>.");
        var getter = ResolvePropertyGetter(comparer, "Default", isStatic: true);
        var equals = ResolveInstanceMethod(comparer, "Equals", [valueType, valueType]);
        return new BoundInvocationExpression(equals, [left, right], new BoundInvocationExpression(getter, []));
    }

    private static BoundExpression CreateBinaryExpression(BinaryOperatorServices services, SyntaxKind kind,
        BoundExpression left, BoundExpression right)
    {
        var leftType = left.Type ?? throw new InvalidOperationException("Missing left operand type.");
        var rightType = right.Type ?? throw new InvalidOperationException("Missing right operand type.");
        if (!BoundBinaryOperator.TryLookup(services, kind, leftType, rightType, out var op))
            throw new InvalidOperationException($"Failed to bind synthesized binary operator '{kind}'.");

        return new BoundBinaryExpression(left, op, right);
    }

    private static NamedTypeSymbol GetInvocationContainingType(MethodSymbol method)
    {
        var owner = method.ContainingType ?? throw new InvalidOperationException("Invocation requires a containing type.");
        if (!owner.IsGenericType || owner is ConstructedNamedTypeSymbol || owner.TypeParameters.IsDefaultOrEmpty)
            return owner;

        return owner.Construct(owner.TypeParameters.Cast<TypeSymbol>().ToArray()) as NamedTypeSymbol
            ?? throw new InvalidOperationException("Failed to construct the invocation owner.");
    }
}
