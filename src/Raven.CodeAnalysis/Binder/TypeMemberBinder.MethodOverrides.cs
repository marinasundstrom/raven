using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal partial class TypeMemberBinder
{
    private static MethodSymbol? FindInheritedMethod(
        SemanticModel model, NamedTypeSymbol owner, string name, bool isStatic,
        (TypeSymbol type, RefKind refKind)[] parameters, ImmutableArray<TypeParameterSymbol> typeParameters,
        TypeSymbol? overrideReturnType)
    {
        TypeSymbol[]? arguments = null;
        for (var parent = owner.BaseType; parent is not null; parent = parent.BaseType)
        {
            // A partial base may declare its signature in a later syntax tree.
            model.TryEnsureSourceTypeMemberSignatureDeclared(parent, name, out var lookupType);
            foreach (var member in lookupType.GetMembers(name))
            {
                if (member is not MethodSymbol method || method.Arity != typeParameters.Length ||
                    method.IsStatic != isStatic || method.Parameters.Length != parameters.Length ||
                    !method.ExplicitInterfaceImplementations.IsDefaultOrEmpty)
                    continue;

                if (overrideReturnType is null && !AccessibilityUtilities.IsAccessible(method, owner))
                    continue;

                // Compare positions in the derived method's type parameter context.
                var signature = method.Arity == 0
                    ? method
                    : method.Construct(arguments ??= typeParameters.Cast<TypeSymbol>().ToArray());
                if (SignaturesMatch(signature, parameters) &&
                    (overrideReturnType is null || OverrideReturnTypesMatch(model.Compilation, signature.ReturnType, overrideReturnType)))
                    return method;
            }
        }

        return null;
    }

    private static bool SignaturesMatch(MethodSymbol existing, (TypeSymbol type, RefKind refKind)[] parameters)
    {
        var existingParameters = existing.Parameters;
        if (existingParameters.Length != parameters.Length)
            return false;

        for (int i = 0; i < parameters.Length; i++)
        {
            var existingParam = existingParameters[i];
            var newParam = parameters[i];

            if (existingParam.RefKind != newParam.refKind)
                return false;

            var existingType = StripNullableReference(existingParam.Type);
            var newType = StripNullableReference(newParam.type);

            if (!SymbolEqualityComparer.Default.Equals(existingType, newType))
                return false;
        }

        return true;
    }

    private static bool OverrideReturnTypesMatch(Compilation compilation, TypeSymbol overriddenReturnType, TypeSymbol overridingReturnType)
    {
        if (overriddenReturnType.TypeKind == TypeKind.Error || overridingReturnType.TypeKind == TypeKind.Error)
            return true;

        if (compilation.SupportsCovariantMethodReturns &&
            compilation.IsCovariantMethodReturn(overriddenReturnType, overridingReturnType))
            return true;

        // A stronger reference-return guarantee preserves the inherited CLR signature.
        // Keep value-nullable storage and unrelated return types on the existing path.
        if (overriddenReturnType is NullableTypeSymbol { UnderlyingType.IsReferenceType: true } nullableBase &&
            overridingReturnType.IsReferenceType && !overridingReturnType.IsNullable &&
            TypesMatchForExplicitImplementation(nullableBase.UnderlyingType, overridingReturnType))
            return true;

        var overriddenProjection = overriddenReturnType.GetNullableAbiProjection();
        var overridingProjection = overridingReturnType.GetNullableAbiProjection();

        if (overriddenProjection == NullableAbiProjection.NullableValueType ||
            overridingProjection == NullableAbiProjection.NullableValueType)
        {
            if (overriddenProjection != overridingProjection)
                return false;
        }
        else if (overriddenReturnType.IsNullable != overridingReturnType.IsNullable &&
                 !IsAnnotatedValueTypeProjection(overriddenReturnType) &&
                 !IsAnnotatedValueTypeProjection(overridingReturnType))
        {
            return false;
        }

        return ReturnTypesMatch(GetOverrideAbiType(overriddenReturnType), GetOverrideAbiType(overridingReturnType));
    }

    private static bool IsAnnotatedValueTypeProjection(TypeSymbol type)
        => type is NullableTypeSymbol nullable &&
           nullable.GetNullableAbiProjection() == NullableAbiProjection.AnnotatedUnderlyingType &&
           nullable.UnderlyingType.IsValueType;

    private static TypeSymbol GetOverrideAbiType(TypeSymbol type)
        => type is NullableTypeSymbol nullable &&
           nullable.GetNullableAbiProjection() == NullableAbiProjection.AnnotatedUnderlyingType
            ? nullable.UnderlyingType
            : type;

    private static bool ReturnTypesMatch(TypeSymbol candidateReturnType, TypeSymbol interfaceReturnType)
    {
        if (TypesMatchForExplicitImplementation(candidateReturnType, interfaceReturnType))
            return true;

        if (candidateReturnType.SpecialType == SpecialType.System_Unit && interfaceReturnType.SpecialType == SpecialType.System_Void)
            return true;

        if (candidateReturnType.SpecialType == SpecialType.System_Void && interfaceReturnType.SpecialType == SpecialType.System_Unit)
            return true;

        return false;
    }

    private static bool TypesMatchForExplicitImplementation(TypeSymbol existingType, TypeSymbol newType)
    {
        var existing = StripNullableReference(existingType);
        var candidate = StripNullableReference(newType);

        if (existing.TypeKind == TypeKind.Error || candidate.TypeKind == TypeKind.Error)
            return true;

        if (existing.MetadataIdentityEquals(candidate))
            return true;

        return SymbolEqualityComparer.Default.Equals(existing, candidate);
    }
}
