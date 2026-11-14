namespace Raven.CodeAnalysis;

// Runtime selection remains owned by Compilation and its target contracts.
internal interface IntrinsicTypeServices
{
    AssemblySymbol Assembly { get; }

    RuntimeUnitContract? RuntimeUnitContract { get; }

    NamedTypeSymbol GetSpecialType(SpecialType specialType);

    NamedTypeSymbol? ResolveRuntimeUnitType();
}
