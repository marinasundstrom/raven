using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal static partial class SynthesizedMethodBodyFactory
{
    internal static BoundBlockStatement CreateRecordCloneBody(NamedTypeSymbol type)
    {
        var copy = type.Constructors.Single(constructor => constructor.Parameters.Length == 1 &&
            SymbolEqualityComparer.Default.Equals(constructor.Parameters[0].Type, type));
        return new BoundBlockStatement([new BoundReturnStatement(new BoundObjectCreationExpression(
            copy, [new BoundSelfExpression(type)]))]);
    }

    internal static BoundBlockStatement CreateRecordCopyConstructorBody(
        OperatorTypeProvider services, MethodSymbol method, SourceNamedTypeSymbol recordType)
    {
        var unit = services.GetSpecialType(SpecialType.System_Unit);
        var source = new BoundParameterAccess(method.Parameters[0]);
        var owner = method.ContainingType!;
        var statements = ImmutableArray.CreateBuilder<BoundStatement>();
        foreach (var field in GetRecordStorageFields(owner, recordType))
        {
            var assignment = new BoundFieldAssignmentExpression(
                new BoundSelfExpression(owner), field, new BoundFieldAccess(source, field), unit);
            statements.Add(new BoundAssignmentStatement(assignment));
        }

        statements.Add(CreateImplicitUnitReturn());
        return new BoundBlockStatement(statements.DrainToImmutable());
    }

    internal static IEnumerable<FieldSymbol> GetRecordStorageFields(
        NamedTypeSymbol? containingType, SourceNamedTypeSymbol recordType)
    {
        // Only a constructed owner needs the field with substituted types.
        var project = containingType is not null && !ReferenceEquals(containingType, recordType);
        foreach (var member in recordType.GetDeclaredMembersWithoutEnsuring())
        {
            if (member is not FieldSymbol { IsStatic: false, IsConst: false } field)
                continue;

            yield return project ? ProjectRecordField(containingType!, field) : field;
        }
    }

    private static FieldSymbol ProjectRecordField(NamedTypeSymbol owner, FieldSymbol field)
    {
        foreach (var member in owner.GetMembers(field.Name))
        {
            if (member is FieldSymbol candidate && (candidate is not SubstitutedFieldSymbol projected || ReferenceEquals(projected.OriginalField, field)))
                return candidate;
        }

        return field;
    }

    internal static MethodSymbol? GetRecordBaseMethod(
        MethodSymbol method, SourceNamedTypeSymbol recordType, string name, int parameterCount)
    {
        if (recordType.IsValueType || recordType.BaseType?.OriginalDefinition is not SourceNamedTypeSymbol { IsRecord: true } ||
            method.ContainingType?.BaseType is not { } baseType)
            return null;

        foreach (var member in baseType.GetMembers(name))
        {
            if (member is not MethodSymbol candidate || candidate.IsStatic || candidate.IsGenericMethod)
                continue;

            var parameters = candidate.Parameters;
            if (parameters.Length == parameterCount && (parameterCount == 0 ||
                parameters[0].RefKind == RefKind.None &&
                SymbolEqualityComparer.Default.Equals(parameters[0].Type.GetNonNullableType(), baseType)))
                return candidate;
        }

        return null;
    }

    private static SourceNamedTypeSymbol? TryGetSourceNamedTypeDefinition(NamedTypeSymbol? typeSymbol)
        => typeSymbol switch
        {
            SourceNamedTypeSymbol sourceType => sourceType,
            ConstructedNamedTypeSymbol { OriginalDefinition: SourceNamedTypeSymbol sourceType } => sourceType,
            _ => null
        };

    internal static ImmutableArray<SourcePropertySymbol> GetNominalDeconstructProperties(SourceNamedTypeSymbol typeSymbol)
    {
        var declared = typeSymbol.DeconstructProperties;
        if (!declared.IsDefaultOrEmpty)
            return declared;
        if (!typeSymbol.IsRecord)
            return [];

        var hierarchy = new Stack<SourceNamedTypeSymbol>();
        var visited = new HashSet<SourceNamedTypeSymbol>(ReferenceEqualityComparer.Instance);
        for (SourceNamedTypeSymbol? current = typeSymbol; current is { IsRecord: true } && visited.Add(current);
            current = current.BaseType?.OriginalDefinition as SourceNamedTypeSymbol)
            hierarchy.Push(current);

        var properties = ImmutableArray.CreateBuilder<SourcePropertySymbol>();
        var seen = new HashSet<SourcePropertySymbol>(SymbolEqualityComparer.Default);
        while (hierarchy.TryPop(out var record))
        {
            foreach (var property in record.RecordProperties)
            {
                if (seen.Add(property))
                    properties.Add(property);
            }
        }

        return properties.DrainToImmutable();
    }
}
