using System;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal static partial class SynthesizedMethodBodyFactory
{
    internal static BoundBlockStatement CreateUnionCarrierConstructorBody(
        BinaryOperatorServices services, MethodSymbol method, SourceUnionSymbol unionSymbol)
    {
        var owner = method.ContainingType ?? throw new InvalidOperationException("Union construction requires a containing type.");
        var statements = ImmutableArray.CreateBuilder<BoundStatement>();
        var unit = services.GetSpecialType(SpecialType.System_Unit);

        // Both targets initialize inactive payload storage before selecting the case.
        foreach (var member in unionSymbol.GetMembers())
        {
            if (member is not FieldSymbol { IsStatic: false, IsConst: false } storage)
                continue;
            statements.Add(new BoundAssignmentStatement(new BoundFieldAssignmentExpression(
                new BoundSelfExpression(owner), storage, new BoundDefaultValueExpression(storage.Type), unit)));
        }

        if (method.Parameters is [var parameter] &&
            FindUnionPayload(unionSymbol, parameter.Type, out var ordinal) is { } payload)
        {
            var receiver = new BoundSelfExpression(owner);
            var tag = new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral,
                GetStoredUnionTag(ordinal), unionSymbol.DiscriminatorField.Type);
            statements.Add(new BoundAssignmentStatement(new BoundFieldAssignmentExpression(
                receiver, unionSymbol.DiscriminatorField, tag, unit)));
            var value = CreateConversion(services, new BoundParameterAccess(parameter), payload.Type);
            statements.Add(new BoundAssignmentStatement(new BoundFieldAssignmentExpression(receiver, payload, value, unit)));
        }

        statements.Add(CreateImplicitUnitReturn());
        return new BoundBlockStatement(statements.DrainToImmutable());
    }

    internal static BoundBlockStatement CreateUnionCaseConstructorBody(BinaryOperatorServices services, MethodSymbol method)
    {
        var owner = method.ContainingType ?? throw new InvalidOperationException("Case construction requires a containing type.");
        var statements = ImmutableArray.CreateBuilder<BoundStatement>();
        var unit = services.GetSpecialType(SpecialType.System_Unit);
        foreach (var parameter in method.Parameters)
        {
            if (parameter.RefKind != RefKind.None)
                continue;

            if (FindCaseField(owner, $"<{parameter.Name}>k__BackingField") is not { } storage)
                continue;
            var value = CreateConversion(services, new BoundParameterAccess(parameter), storage.Type);
            statements.Add(new BoundAssignmentStatement(new BoundFieldAssignmentExpression(
                new BoundSelfExpression(owner), storage, value, unit)));
        }

        statements.Add(CreateImplicitUnitReturn());
        return new BoundBlockStatement(statements.DrainToImmutable());
    }

    internal static BoundBlockStatement CreateUnionCasePropertyGetterBody(MethodSymbol method, PropertySymbol property)
    {
        if (property is not SourcePropertySymbol { BackingField: SourceFieldSymbol backing })
            return CreateImplicitUnitReturnBody();
        var owner = method.ContainingType;
        var storage = owner is null ? backing : FindCaseField(owner, backing.Name) ?? backing;
        var receiver = property.IsStatic ? null : new BoundSelfExpression(owner!);
        return new BoundBlockStatement([new BoundReturnStatement(new BoundFieldAccess(receiver, storage))]);
    }

    private static FieldSymbol? FindCaseField(NamedTypeSymbol owner, string name)
    {
        foreach (var member in owner.GetMembers(name))
        {
            if (member is FieldSymbol storage)
                return storage;
        }

        return null;
    }

    internal static SourceUnionSymbol? TryGetSourceDiscriminatedUnionDefinition(NamedTypeSymbol? type)
        => type switch
        {
            SourceUnionSymbol source => source,
            ConstructedNamedTypeSymbol { OriginalDefinition: SourceUnionSymbol definition } => definition,
            _ => null
        };

    internal static UnionCaseTypeSymbol? TryGetUnionCaseType(NamedTypeSymbol? type)
        => type switch
        {
            SourceUnionCaseTypeSymbol source => source,
            ConstructedNamedTypeSymbol { OriginalDefinition: SourceUnionCaseTypeSymbol } constructed => constructed,
            _ => null
        };

    internal static PropertySymbol? TryGetSynthesizableUnionCaseProperty(MethodSymbol method)
    {
        if (method.ContainingType.TryGetUnionCase() is null || method.ContainingSymbol is not PropertySymbol property)
            return null;
        var original = property.OriginalDefinition as PropertySymbol ?? property;
        return original is SourcePropertySymbol { BackingField: SourceFieldSymbol } source ? source : null;
    }

    internal static FieldSymbol? FindUnionPayload(SourceUnionSymbol unionSymbol, TypeSymbol memberType, out int ordinal)
    {
        // A case stored in a different union has the outer union's slot and tag.
        if (memberType.TryGetUnionCase() is { } caseType &&
            ReferenceEquals(caseType.Union.OriginalDefinition, unionSymbol))
        {
            ordinal = caseType.Ordinal;
            return UnionFieldUtilities.GetRequiredPayloadField(unionSymbol, caseType);
        }

        var fields = GetUnionPayloadFields(unionSymbol);
        var normalized = UnionContentNullability.GetNonNullContentType(memberType, out _);
        for (var index = 0; index < fields.Length; index++)
        {
            var storage = fields[index];
            var content = UnionContentNullability.GetNonNullContentType(storage.Type, out _);
            if (SymbolEqualityComparer.Default.Equals(content, normalized))
            {
                ordinal = index;
                return storage;
            }
        }

        ordinal = -1;
        return null;
    }

    private static ImmutableArray<FieldSymbol> GetUnionPayloadFields(SourceUnionSymbol unionSymbol)
    {
        var fields = unionSymbol.PayloadFields;
        if (!fields.IsDefaultOrEmpty)
            return fields;

        var fallback = ImmutableArray.CreateBuilder<FieldSymbol>();
        foreach (var member in unionSymbol.GetMembers())
        {
            if (member is SourceFieldSymbol storage && UnionFieldUtilities.IsPayloadFieldName(storage.Name))
                fallback.Add(storage);
        }

        return fallback.DrainToImmutable();
    }

    private static BoundExpression CreateUnionTagEquality(BinaryOperatorServices services, MethodSymbol method,
        SourceUnionSymbol unionSymbol, int ordinal)
    {
        var tag = unionSymbol.DiscriminatorField;
        var access = new BoundFieldAccess(new BoundSelfExpression(method.ContainingType!), tag);
        var literal = new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, GetStoredUnionTag(ordinal), tag.Type);
        return CreateBinaryExpression(services, SyntaxKind.EqualsEqualsToken, access, literal);
    }

    internal static byte GetStoredUnionTag(int ordinal) => checked((byte)(ordinal + 1));
}
