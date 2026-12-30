using System;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal static partial class SynthesizedMethodBodyFactory
{
    internal static BoundBlockStatement CreateUnionValuePropertyGetterBody(
        SynthesizedExpressionServices services, MethodSymbol method, SourceUnionSymbol unionSymbol)
    {
        var statements = ImmutableArray.CreateBuilder<BoundStatement>();
        var objectType = services.GetSpecialType(SpecialType.System_Object);
        var returnsObject = SymbolEqualityComparer.Default.Equals(method.ReturnType, objectType);
        foreach (var candidate in unionSymbol.DeclaredCaseTypes)
        {
            if (candidate is not SourceUnionCaseTypeSymbol item)
                continue;
            var payload = UnionFieldUtilities.GetRequiredPayloadField(unionSymbol, item);
            statements.Add(CreateUnionValueBranch(services, method, unionSymbol, item.Ordinal, payload, objectType, returnsObject));
        }

        if (statements.Count == 0)
        {
            var fields = GetUnionPayloadFields(unionSymbol);
            for (var index = 0; index < fields.Length; index++)
                statements.Add(CreateUnionValueBranch(services, method, unionSymbol, index, fields[index], objectType, returnsObject));
        }

        statements.Add(new BoundReturnStatement(CreateNullLiteral(services)));
        return new BoundBlockStatement(statements.DrainToImmutable());
    }

    private static BoundIfStatement CreateUnionValueBranch(BinaryOperatorServices services, MethodSymbol method,
        SourceUnionSymbol unionSymbol, int ordinal, FieldSymbol payload, TypeSymbol objectType, bool returnsObject)
    {
        var access = new BoundFieldAccess(new BoundSelfExpression(method.ContainingType!), payload);
        var boxed = CreateConversion(services, access, objectType);
        var value = returnsObject ? boxed : CreateConversion(services, boxed, method.ReturnType);
        return new BoundIfStatement(CreateUnionTagEquality(services, method, unionSymbol, ordinal), new BoundReturnStatement(value));
    }

    internal static BoundBlockStatement CreateUnionHasValuePropertyGetterBody(
        SynthesizedExpressionServices services, MethodSymbol method, SourceUnionSymbol unionSymbol)
        => new([new BoundReturnStatement(CreateUnionHasValueCheck(services, method, unionSymbol))]);

    private static BoundExpression CreateUnionHasValueCheck(SynthesizedExpressionServices services,
        MethodSymbol method, SourceUnionSymbol unionSymbol)
    {
        var property = unionSymbol.GetMembers("Value").OfType<PropertySymbol>()
            .FirstOrDefault(static candidate => candidate.GetMethod is not null)
            ?? throw new InvalidOperationException($"Union '{unionSymbol.Name}' is missing synthesized Value property.");
        return CreateBinaryExpression(services, SyntaxKind.NotEqualsToken,
            CreateSelfPropertyGetterAccess(method, property), CreateNullLiteral(services));
    }

    internal static BoundBlockStatement CreateUnionTryGetValueBody(SynthesizedExpressionServices services,
        MethodSymbol method, SourceUnionSymbol unionSymbol, ParameterSymbol target)
    {
        var output = new BoundParameterAccess(target);
        var targetType = target.GetByRefElementType();
        var unit = services.GetSpecialType(SpecialType.System_Unit);
        var initialize = new BoundAssignmentStatement(new BoundByRefAssignmentExpression(
            output, targetType, new BoundDefaultValueExpression(targetType), unit));
        var failure = new BoundReturnStatement(CreateBoolLiteral(services, false));
        if (FindUnionPayload(unionSymbol, targetType, out var ordinal) is not { } payload)
            return new BoundBlockStatement([initialize, failure]);

        var access = new BoundFieldAccess(new BoundSelfExpression(method.ContainingType!), payload);
        var converted = CreateConversion(services, access, targetType);
        var success = new BoundBlockStatement([
            new BoundAssignmentStatement(new BoundByRefAssignmentExpression(output, targetType, converted, unit)),
            new BoundReturnStatement(CreateBoolLiteral(services, true))
        ]);
        BoundStatement body = UnionContentNullability.IsNullableContentType(payload.Type)
            ? new BoundIfStatement(CreateUnionHasValueCheck(services, method, unionSymbol), success)
            : success;

        return new BoundBlockStatement([
            initialize,
            new BoundIfStatement(CreateUnionTagEquality(services, method, unionSymbol, ordinal), body),
            failure
        ]);
    }
}
