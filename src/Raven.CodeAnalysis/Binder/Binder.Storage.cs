using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal abstract partial class Binder
{
    internal TypeSymbol EnsureTypeValidForStorageLocation(TypeSymbol type, Location location)
    {
        if (type.TypeKind == TypeKind.Error)
            return type;

        if (ValidateStorageComponents(type, location))
            return ((TypeSyntaxLookupServices)BindingRuntime).ErrorTypeSymbol;

        if (FindStaticStorageType(type) is not { } staticType)
            return type;

        var display = staticType.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat);
        _diagnostics.ReportStaticTypeCannotBeUsedAsStorageType(display, location);
        return ((TypeSyntaxLookupServices)BindingRuntime).ErrorTypeSymbol;
    }

    // Only illegal array elements invalidate storage here. Report constraint
    // failures without discarding a signature before source bases are bound.
    private bool ValidateStorageComponents(TypeSymbol type, Location location)
    {
        switch (type)
        {
            case ArrayTypeSymbol array:
                var element = array.ElementType;
                var invalid = ValidateStorageComponents(element, location);
                if (!SemanticFacts.MayBeRefLike(element))
                    return invalid;

                var display = element.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat);
                _diagnostics.ReportRefLikeTypeCannotBeUsedAsArrayElement(display, location);
                return true;
            case NullableTypeSymbol nullable:
                return ValidateStorageComponents(nullable.UnderlyingType, location);
            case RefTypeSymbol reference:
                return ValidateStorageComponents(reference.ElementType, location);
            case AddressTypeSymbol address:
                return ValidateStorageComponents(address.ReferencedType, location);
            case NamedTypeSymbol named when !named.IsUnboundGenericType:
                var invalidArray = named.ContainingType is { } owner && ValidateStorageComponents(owner, location);
                var arguments = named.TypeArguments;
                if (!arguments.IsDefaultOrEmpty)
                {
                    foreach (var argument in arguments)
                        invalidArray |= ValidateStorageComponents(argument, location);

                    ValidateTypeArgumentConstraints(named, arguments, _ => location);
                }

                return invalidArray;
            default:
                return false;
        }
    }

    internal TypeSymbol EnsureTypeValidForField(TypeSymbol type, Location location)
    {
        type = EnsureTypeValidForStorageLocation(type, location);
        if (type.TypeKind == TypeKind.Error)
            return type;

        var containingType = ContainingSymbol as NamedTypeSymbol ?? ContainingSymbol?.ContainingType;
        if (SemanticFacts.MayBeRefLike(type) &&
            containingType is not { IsRefLikeType: true })
        {
            var display = type.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat);
            var containingDisplay = containingType?.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat) ?? "<global>";
            _diagnostics.ReportRefLikeTypeCannotBeUsedAsField(display, containingDisplay, location);
            return ((TypeSyntaxLookupServices)BindingRuntime).ErrorTypeSymbol;
        }

        return type;
    }

    private static NamedTypeSymbol? FindStaticStorageType(TypeSymbol type)
    {
        switch (type)
        {
            case NamedTypeSymbol named:
                if (named.IsStatic)
                    return named;

                foreach (var argument in named.TypeArguments)
                    if (FindStaticStorageType(argument) is { } result)
                        return result;
                return null;
            case ArrayTypeSymbol array:
                return FindStaticStorageType(array.ElementType);
            case NullableTypeSymbol nullable:
                return FindStaticStorageType(nullable.UnderlyingType);
            case RefTypeSymbol reference:
                return FindStaticStorageType(reference.ElementType);
            case AddressTypeSymbol address:
                return FindStaticStorageType(address.ReferencedType);
            default:
                return null;
        }
    }
}
