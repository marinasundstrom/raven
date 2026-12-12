using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal interface TypeConstructionServices : IntrinsicTypeServices
{
    NamespaceSymbol? SystemNamespace { get; }
    TypeSymbol ErrorTypeSymbol { get; }
    bool UsesStructuralFunctions { get; }
    bool UsesStructuralTuples { get; }
    bool UsesInhabitedDelegateResults { get; }
    NamedTypeSymbol? GetTypeByMetadataName(string metadataName);
    NamedTypeSymbol? ResolveTupleDefinition(int arity);
    NamedTypeSymbol GetOrAddSynthesizedDelegate(ImmutableArray<TypeSymbol> parameters, ImmutableArray<RefKind> refKinds, TypeSymbol result);
}

public partial class Compilation
{
    /// <summary>
    /// Creates a normalized semantic intersection, or returns its sole remaining
    /// constituent. This does not select a runtime representation.
    /// </summary>
    public TypeSymbol CreateIntersectionTypeSymbol(params TypeSymbol[] constituentTypes)
        => IntersectionTypeSymbolImplementation.Create(constituentTypes);

    /// <summary>Creates an experimental structural union without selecting a carrier representation.</summary>
    public TypeSymbol CreateStructuralUnionTypeSymbol(params TypeSymbol[] constituentTypes)
        => StructuralUnionTypeSymbolImplementation.Create(constituentTypes);

    public TypeSymbol CreatePointerTypeSymbol(TypeSymbol pointedAtType)
    {
        return new PointerTypeSymbolImplementation(pointedAtType);
    }

    public TypeSymbol ConstructGenericType(NamedTypeSymbol genericDefinition, TypeSymbol[] typeArgs)
    {
        return genericDefinition.Construct(typeArgs);
    }

    internal static TypeSymbol CreateArrayTypeSymbol(TypeConstructionServices services, TypeSymbol elementType, int rank, int? fixedLength)
    {
        var ns = services.SystemNamespace;
        return new ArrayTypeSymbolImplementation(services.GetSpecialType(SpecialType.System_Array), elementType, ns, null, ns, [], rank, fixedLength);
    }

    internal static TypeSymbol CreateFunctionTypeSymbol(
        TypeConstructionServices services, TypeSymbol[] parameterTypes, TypeSymbol returnType, bool applyRuntimeResultPolicy)
    {
        var isAction = returnType.SpecialType is SpecialType.System_Void or SpecialType.System_Unit;
        if (isAction && applyRuntimeResultPolicy && services.UsesInhabitedDelegateResults)
        {
            returnType = services.GetSpecialType(SpecialType.System_Unit);
            isAction = false;
        }

        if (services.UsesStructuralFunctions)
            return new StructuralFunctionTypeSymbol(parameterTypes.ToImmutableArray(), DefaultRefKinds(parameterTypes.Length),
                returnType, services.GetSpecialType(SpecialType.System_Object), services as SourceDeclarationServices);

        var name = isAction ? "Action" : "Func";
        var arity = parameterTypes.Length + (isAction ? 0 : 1);
        var definition = ResolveDelegate(services, name, arity);
        if (definition is null)
            return services.GetOrAddSynthesizedDelegate(parameterTypes.ToImmutableArray(), DefaultRefKinds(parameterTypes.Length), returnType);

        if (arity == 0)
            return definition;

        var arguments = new TypeSymbol[arity];
        Array.Copy(parameterTypes, arguments, parameterTypes.Length);
        if (!isAction)
            arguments[^1] = returnType;
        return definition.Construct(arguments);
    }

    private static NamedTypeSymbol? ResolveDelegate(TypeConstructionServices services, string name, int arity)
    {
        if (services.SystemNamespace is { } system)
        {
            foreach (var member in system.GetMembers(name))
            {
                if (member is NamedTypeSymbol type && type.Arity == arity)
                    return type;
            }
        }

        return services.GetTypeByMetadataName(arity == 0 ? $"System.{name}" : $"System.{name}`{arity}");
    }

    private static ImmutableArray<RefKind> DefaultRefKinds(int count)
        => ImmutableArray.CreateRange(Enumerable.Repeat(RefKind.None, count));

    internal static TypeSymbol CreateTupleTypeSymbol(
        TypeConstructionServices services, IEnumerable<(string? name, TypeSymbol type)> elements)
    {
        var items = elements.ToArray();
        if (items.Length == 0)
            return services.GetSpecialType(SpecialType.System_Unit);

        if (services.UsesStructuralTuples)
            return new StructuralTupleTypeSymbol(items);

        var types = new TypeSymbol[items.Length];
        for (var i = 0; i < items.Length; i++)
            types[i] = items[i].type;

        var storage = TupleStorageLayout.Construct(types, services.ResolveTupleDefinition);
        if (storage is null)
            return services.ErrorTypeSymbol;

        return (TypeSymbol?)TupleStorageLayout.Project(storage, TupleStorageLayout.Describe(storage), items) ?? services.ErrorTypeSymbol;
    }
}
