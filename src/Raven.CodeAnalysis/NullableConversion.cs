using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal interface NullableConversionServices
{
    Conversion ClassifyConversion(TypeSymbol source, TypeSymbol destination, bool includeUserDefined);
}

internal static class NullableConversion
{
    internal static TypeSymbol NormalizeExplicitGeneric(TypeSymbol type)
    {
        if (type is not NamedTypeSymbol named)
            return type;

        if (named.SpecialType != SpecialType.System_Nullable_T &&
            named is not
            {
                Name: "Nullable", Arity: 1, ContainingType: null,
                ContainingNamespace: { Name: "System", ContainingNamespace.IsGlobalNamespace: true }
            })
            return type;

        var arguments = named.TypeArguments;
        return arguments.Length == 1 ? arguments[0].GetNullableType() : type;
    }

    internal static TypeSymbol NormalizeForClassification(TypeSymbol type)
    {
        // Substituting a value type into unconstrained T? preserves its storage.
        var normalized = NormalizeExplicitGeneric(type);
        return normalized is NullableTypeSymbol
        {
            AbiProjection: NullableAbiProjection.AnnotatedUnderlyingType,
            UnderlyingType.IsValueType: true
        } annotation ? annotation.UnderlyingType : normalized;
    }

    internal static Conversion Classify(NullableConversionServices host, TypeSymbol source,
        TypeSymbol destination, bool includeUserDefined)
    {
        if (source is NullableTypeSymbol nullableSource)
        {
            var from = nullableSource.UnderlyingType;
            if (destination is NullableTypeSymbol nullableTarget)
            {
                var to = nullableTarget.UnderlyingType;
                if (from.IsValueType == to.IsValueType)
                {
                    var inner = host.ClassifyConversion(from, to, includeUserDefined);
                    // Reference annotations do not lift an operator or skip the call for null.
                    if (inner.IsUserDefined && from.IsReferenceType && to.IsReferenceType)
                        return inner;
                    if (inner.Exists)
                        return Lift(inner, inner.IsImplicit, inner.IsIdentity, inner.IsReference || !to.IsValueType);
                }
                else if (to.IsValueType)
                {
                    // A null box unboxes to an empty nullable value.
                    var unbox = host.ClassifyConversion(from, to, false);
                    if (unbox.IsUnboxing)
                        return Lift(unbox, false, false, false);
                }
            }
            else if (from.IsReferenceType && destination.IsReferenceType)
            {
                var cast = host.ClassifyConversion(from, destination, false);
                if (cast.IsIdentity || cast.IsReference)
                    return new Conversion(isReference: true, isAlias: cast.IsAlias);
            }

            if (from.IsValueType)
            {
                var inner = host.ClassifyConversion(from, destination, includeUserDefined);
                if (inner.Exists)
                    return Lift(inner, !destination.IsValueType && inner.IsImplicit, inner.IsIdentity, inner.IsReference);
            }
        }

        if (destination is not NullableTypeSymbol target)
            return Conversion.None;

        var underlying = host.ClassifyConversion(source, target.UnderlyingType, includeUserDefined);
        if (!underlying.Exists || !target.UnderlyingType.IsValueType)
            return underlying;

        return Lift(underlying, underlying.IsImplicit, false, underlying.IsReference);
    }

    private static Conversion Lift(Conversion inner, bool isImplicit, bool isIdentity, bool isReference) =>
        new(isImplicit: isImplicit, isIdentity: isIdentity, isReference: isReference,
            isNumeric: inner.IsNumeric, isBoxing: inner.IsBoxing, isUnboxing: inner.IsUnboxing,
            isPointer: inner.IsPointer, isDiscriminatedUnion: inner.IsUnion, isLifted: true,
            isUserDefined: inner.IsUserDefined, isAlias: inner.IsAlias,
            methodSymbol: inner.MethodSymbol, constructorSymbol: inner.ConstructorSymbol);
}
