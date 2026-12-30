using Raven.CodeAnalysis.Documentation;
using Raven.CodeAnalysis.Metadata;

namespace Raven.CodeAnalysis.Symbols;

internal static partial class ExternalDocumentationProvider
{
    public static DocumentationComment? GetDocumentationComment(PESymbol symbol)
    {
        var memberId = symbol.DocumentationMemberId;
        if (memberId.Length == 0 || !TryGetAssemblyLocation(symbol, out var assemblyLocation))
            return null;

        return GetDocumentationComment(assemblyLocation, memberId, symbol.DocumentationFallbackMemberId);
    }

    private static bool TryGetAssemblyLocation(PESymbol symbol, out string assemblyLocation)
    {
        assemblyLocation = string.Empty;

        try
        {
            if (symbol.ContainingAssembly is not ReflectionAssemblySymbol peAssembly)
                return false;

            if (!string.IsNullOrWhiteSpace(peAssembly.AssemblyPath))
            {
                assemblyLocation = peAssembly.AssemblyPath!;
                return true;
            }

            var assembly = peAssembly.GetAssemblyInfo();
            assemblyLocation = assembly.Location;
            return !string.IsNullOrWhiteSpace(assemblyLocation);
        }
        catch
        {
            return false;
        }
    }
}
