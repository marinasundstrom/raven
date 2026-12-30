using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal partial class TypeMemberBinder
{
    private PropertySymbol? ResolvePropertyOverride(string name, TypeSymbol propertyType, bool isStatic,
        bool isIndexer, (TypeSymbol type, RefKind refKind)[] signature, bool hasGetter, bool hasSetter, Location location)
    {
        var kind = isIndexer ? "indexer" : "property";
        var candidate = FindPropertyOverrideCandidate(RequiredSemanticModel, _containingType.BaseType, name, propertyType,
            isStatic, isIndexer, signature, readOnlyOverride: hasGetter && !hasSetter);
        if (candidate is null || hasGetter && candidate.GetMethod is not { IsVirtual: true })
            _diagnostics.ReportOverrideMemberNotFound(name, kind, location);
        else if (hasGetter && candidate.GetMethod is { IsFinal: true })
            _diagnostics.ReportCannotOverrideSealedMember(name, candidate.Name, location);
        else if (hasSetter && candidate.SetMethod is not { IsVirtual: true })
            _diagnostics.ReportOverrideMemberNotFound(name, kind, location);
        else if (hasSetter && candidate.SetMethod is { IsFinal: true })
            _diagnostics.ReportCannotOverrideSealedMember(name, candidate.Name, location);
        else
            return candidate;

        return null;
    }

    internal static PropertySymbol? FindPropertyOverrideCandidate(
        SemanticModel model, NamedTypeSymbol? baseType, string name, TypeSymbol propertyType,
        bool isStatic, bool isIndexer, (TypeSymbol type, RefKind refKind)[] parameters, bool readOnlyOverride = false)
    {
        var newType = StripNullableReference(propertyType);
        for (; baseType is not null; baseType = baseType.BaseType)
        {
            model.TryEnsureSourceTypeMemberSignatureDeclared(baseType, name, out var lookupType);
            foreach (var member in lookupType.GetMembers(name))
            {
                if (member is not PropertySymbol property)
                    continue;

                // Explicit implementations belong to the interface slot, not the
                // class's overridable member set, even when the simple names match.
                if (!property.ExplicitInterfaceImplementations.IsDefaultOrEmpty)
                    continue;

                if (property.IsIndexer != isIndexer)
                    continue;

                if (property.IsStatic != isStatic)
                    continue;

                if (isIndexer && !IndexerParametersMatch(property, parameters))
                    continue;

                if (SymbolEqualityComparer.Default.Equals(StripNullableReference(property.Type), newType))
                    return property;

                // Only getter-only slots can safely narrow the returned reference.
                if (readOnlyOverride && property.GetMethod is not null && property.SetMethod is null &&
                    model.Compilation.SupportsCovariantMethodReturns &&
                    model.Compilation.IsCovariantMethodReturn(property.Type, propertyType))
                    return property;
            }
        }

        return null;
    }

    private static bool IndexerParametersMatch(PropertySymbol property, (TypeSymbol type, RefKind refKind)[] parameters)
    {
        MethodSymbol? accessor = property.GetMethod ?? property.SetMethod;
        if (accessor is null)
            return false;

        var accessorParameters = accessor.Parameters;
        var compareLength = accessor.MethodKind == MethodKind.PropertySet
            ? accessorParameters.Length - 1
            : accessorParameters.Length;

        if (compareLength != parameters.Length)
            return false;

        for (int i = 0; i < parameters.Length; i++)
        {
            var accessorParam = accessorParameters[i];
            var expected = parameters[i];

            if (accessorParam.RefKind != expected.refKind)
                return false;

            var accessorType = StripNullableReference(accessorParam.Type);
            var expectedType = StripNullableReference(expected.type);

            if (!SymbolEqualityComparer.Default.Equals(accessorType, expectedType))
                return false;
        }

        return true;
    }

    private static TypeSymbol StripNullableReference(TypeSymbol type)
    {
        if (type is NullableTypeSymbol nt && !nt.UnderlyingType.IsValueType)
            return StripNullableReference(nt.UnderlyingType);

        return type;
    }
}
