using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Metadata;

namespace Raven.CodeAnalysis.Symbols;

internal partial class PENamedTypeSymbol
{
    bool IArrayTypeProvider.AreInterfacesComplete =>
        _reflectionTypeLoader.AreArrayInterfacesComplete;

    ImmutableArray<Symbol> IArrayTypeProvider.GetMembers(ArrayTypeSymbol array)
    {
        var members = GetMembers();
        if (!array.IsSZArray || _reflectionTypeLoader.RuntimeIterationContract?.ArrayShapeTypeName is null)
            return members;
        // Interface members keep their interface owner so calls use normal dispatch.
        var projected = ((IArrayTypeProvider)this).GetAdditionalInterfaces(array).SelectMany(i => i.GetMembers())
            .Where(m => !m.IsStatic).ToImmutableArray();
        var contract = _reflectionTypeLoader.RuntimeIterationContract!;
        var shape = _reflectionTypeLoader.GetTypeByMetadataName(contract.ArrayShapeTypeName!);
        if (shape is { TypeKind: TypeKind.Class, Arity: 1 } &&
            shape.ContainingAssembly?.Name == contract.AssemblyName &&
            shape.Construct(array.ElementType) is NamedTypeSymbol constructedShape)
        {
            // Retain the metadata owner for real target members. A vector's storage and
            // signatures stay arrays; member references name the configured generic shape.
            projected = projected.AddRange(constructedShape.GetMembers()
                .Where(m => m is MethodSymbol or PropertySymbol &&
                    m.DeclaredAccessibility == Accessibility.Public &&
                    m is not MethodSymbol { MethodKind: MethodKind.Constructor or MethodKind.StaticConstructor } &&
                    !projected.Any(existing => existing.Name == m.Name)));
        }
        return projected.AddRange(members.Where(m => !projected.Any(p => p.Name == m.Name)));
    }

    ImmutableArray<NamedTypeSymbol> IArrayTypeProvider.GetAdditionalInterfaces(ArrayTypeSymbol array)
    {
        if (!array.IsSZArray)
        {
            return ImmutableArray<NamedTypeSymbol>.Empty;
        }

        var builder = ImmutableArray.CreateBuilder<NamedTypeSymbol>();

        // A target can describe its vector interfaces on a regular generic class.
        // Explicit but invalid metadata must not invent host-runtime interfaces.
        if (_reflectionTypeLoader.RuntimeIterationContract is { ArrayShapeTypeName: not null } shapeContract)
        {
            var shape = _reflectionTypeLoader.GetTypeByMetadataName(shapeContract.ArrayShapeTypeName);
            if (shape is { TypeKind: TypeKind.Class, Arity: 1 } &&
                shape.ContainingAssembly?.Name == shapeContract.AssemblyName &&
                shape.Construct(array.ElementType) is NamedTypeSymbol constructedShape)
            {
                foreach (var implemented in constructedShape.AllInterfaces)
                    AddUniqueArrayInterface(builder, implemented);
            }
            return builder.ToImmutable();
        }

        if (_reflectionTypeLoader.RuntimeIterationContract is { ArraysImplementIterable: true } contract)
        {
            var definition = _reflectionTypeLoader.GetTypeByMetadataName(contract.IterableTypeName);
            if (definition is { TypeKind: TypeKind.Interface, Arity: 1 } &&
                definition.ContainingAssembly?.Name == contract.AssemblyName &&
                definition.Construct(array.ElementType) is NamedTypeSymbol constructed)
                AddUniqueArrayInterface(builder, constructed);
            return builder.ToImmutable();
        }

        AddConstructedArrayInterface(array, builder, "System.Collections.Generic.IEnumerable`1");
        AddConstructedArrayInterface(array, builder, "System.Collections.Generic.ICollection`1");
        AddConstructedArrayInterface(array, builder, "System.Collections.Generic.IList`1");
        AddConstructedArrayInterface(array, builder, "System.Collections.Generic.IReadOnlyCollection`1");
        AddConstructedArrayInterface(array, builder, "System.Collections.Generic.IReadOnlyList`1");

        return builder.ToImmutable();
    }

    private void AddConstructedArrayInterface(ArrayTypeSymbol array, ImmutableArray<NamedTypeSymbol>.Builder builder, string metadataName)
    {
        if (TryResolveArrayInterface(array, metadataName) is not NamedTypeSymbol definition)
            return;

        if (!definition.IsGenericType || definition.Arity != 1)
            return;

        if (definition.Construct(array.ElementType) is not NamedTypeSymbol constructed)
            return;

        AddUniqueArrayInterface(builder, constructed);
    }

    private static NamedTypeSymbol? TryResolveArrayInterface(ArrayTypeSymbol array, string metadataName)
    {
        if (array.BaseType?.ContainingAssembly?.GetTypeByMetadataName(metadataName) is NamedTypeSymbol resolved)
            return resolved;

        return array.ContainingAssembly?.GetTypeByMetadataName(metadataName);
    }

    private static void AddUniqueArrayInterface(ImmutableArray<NamedTypeSymbol>.Builder builder, NamedTypeSymbol symbol)
    {
        foreach (var existing in builder)
        {
            if (SymbolEqualityComparer.Default.Equals(existing, symbol))
                return;
        }

        builder.Add(symbol);
    }
}
