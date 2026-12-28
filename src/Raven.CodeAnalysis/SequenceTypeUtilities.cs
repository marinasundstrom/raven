using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal static class SequenceTypeUtilities
{
    public static ITypeSymbol? TryGetElementType(Compilation compilation, ITypeSymbol type)
    {
        type = type.GetNonNullableType();
        type = type.UnwrapLiteralType() ?? type;

        if (type is IArrayTypeSymbol arrayType)
            return arrayType.ElementType;

        if (type.SpecialType == SpecialType.System_String)
            return compilation.GetSpecialType(SpecialType.System_Char);

        if (type is not INamedTypeSymbol namedType)
            return null;

        if (compilation.Options.RuntimeIterationContract is { } contract)
        {
            var iterable = compilation.GetTypeByMetadataName(contract.IterableTypeName);
            if (iterable?.ContainingAssembly?.Name != contract.AssemblyName)
                return null;
            var matches = EnumerateSelfAndInterfaces(namedType)
                .Where(candidate => candidate.TypeArguments.Length == 1 &&
                    SymbolEqualityComparer.Default.Equals(candidate.OriginalDefinition, iterable))
                .Take(2).ToArray();
            return matches.Length == 1 ? matches[0].TypeArguments[0] : null;
        }

        foreach (var candidate in EnumerateSelfAndInterfaces(namedType))
        {
            if (candidate.TypeArguments.Length == 1 &&
                candidate.Name is "IEnumerable" or "IAsyncEnumerable")
            {
                return candidate.TypeArguments[0];
            }
        }

        return null;
    }

    private static IEnumerable<INamedTypeSymbol> EnumerateSelfAndInterfaces(INamedTypeSymbol type)
    {
        yield return type;
        foreach (var @interface in type.AllInterfaces)
            yield return @interface;
    }
}
