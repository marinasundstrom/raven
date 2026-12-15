using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal static class BoxingConversion
{
    internal static Conversion Classify(TypeSymbol source, TypeSymbol destination, bool supportsProjection)
    {
        // An open result may specialize to either a value or a reference.
        if (supportsProjection)
        {
            if (source is FunctionReturnTypeSymbol && destination.SpecialType == SpecialType.System_Object)
                return new Conversion(isImplicit: true, isBoxing: true);

            if (destination is FunctionReturnTypeSymbol && source.GetNonNullableType().SpecialType == SpecialType.System_Object)
                return new Conversion(isUnboxing: true);
        }

        if (source.IsValueType && CanBox(source, destination))
            return new Conversion(isImplicit: true, isBoxing: true);

        if (destination.IsValueType && CanBox(destination, source))
            return new Conversion(isUnboxing: true);

        return Conversion.None;
    }

    private static bool CanBox(TypeSymbol value, TypeSymbol carrier)
    {
        if (carrier.SpecialType is SpecialType.System_Object or SpecialType.System_ValueType)
            return true;

        if (value.TypeKind == TypeKind.Enum && carrier.SpecialType == SpecialType.System_Enum)
            return true;

        return carrier is NamedTypeSymbol { TypeKind: TypeKind.Interface } contract &&
            SemanticFacts.ImplementsInterface(value, contract, SymbolEqualityComparer.Default);
    }
}
