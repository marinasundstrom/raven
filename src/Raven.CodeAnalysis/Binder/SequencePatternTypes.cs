using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

using ElementKind = Raven.CodeAnalysis.BoundPositionalPattern.SequenceElementKind;

namespace Raven.CodeAnalysis;

internal static class SequencePatternTypes
{
    internal static TypeSymbol? Element(Compilation compilation, TypeSymbol input) => input switch
    {
        { TypeKind: TypeKind.Error } => null,
        ArrayTypeSymbol array => array.ElementType,
        { SpecialType: SpecialType.System_String } => compilation.GetSpecialType(SpecialType.System_Char),
        _ => SequenceCollectionMembers.Resolve(input)?.ElementType
    };

    internal static TypeSymbol Slice(Compilation compilation, TypeSymbol input, TypeSymbol item, int? length)
    {
        if (input.SpecialType == SpecialType.System_String)
            return compilation.GetSpecialType(SpecialType.System_String);
        if (input is NamedTypeSymbol { OriginalDefinition: NamedTypeSymbol definition } &&
            compilation.PreservesSequenceSlice(definition))
            return definition.Construct(item);
        return compilation.CreateArrayTypeSymbol(item, fixedLength: length);
    }

    internal static TypeSymbol PatternElement(SequencePatternServices services, TypeSymbol input, TypeSymbol item,
        ImmutableArray<int> widths, ImmutableArray<ElementKind> kinds, int rest, int index)
    {
        var kind = kinds[index];
        if (kind == ElementKind.Single)
            return item;

        var length = (input as ArrayTypeSymbol)?.FixedLength;
        var required = 0;
        if (length is int size && kind == ElementKind.RestSegment)
        {
            if (rest < 0)
                return services.GetSliceType(input, item, null);

            foreach (var width in widths)
            {
                if (width <= 0)
                    continue;
                if (width > size - required)
                    return services.GetSliceType(input, item, null);
                required += width;
            }
        }
        return SequencePatternBinding.ElementType(services, input, item, length, kind, widths[index], required);
    }
}
