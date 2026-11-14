using Raven.CodeAnalysis.Documentation;

namespace Raven.CodeAnalysis.Symbols;

internal static partial class ExternalDocumentationProvider
{
    public static DocumentationComment? GetDocumentationComment(PESymbol symbol)
    {
        if (!TryGetMemberId(symbol, out var memberId) ||
            !TryGetAssemblyLocation(symbol, out var assemblyLocation))
            return null;

        // Preserve the lazy physical-carrier fallback for projected union cases.
        Func<string?>? fallback = symbol is PEUnionCaseSymbol unionCase
            ? () => DocumentationCommentIdBuilder.GetTypeMemberId(unionCase.GetTypeInfo().AsType())
            : null;
        return GetDocumentationComment(assemblyLocation, memberId, fallback);
    }

    private static bool TryGetAssemblyLocation(PESymbol symbol, out string assemblyLocation)
    {
        assemblyLocation = string.Empty;

        try
        {
            if (symbol.ContainingAssembly is not PEAssemblySymbol peAssembly)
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

    private static bool TryGetMemberId(PESymbol symbol, out string memberId)
    {
        memberId = symbol switch
        {
            PENamespaceSymbol { IsGlobalNamespace: false } ns => "N:" + ns.ToMetadataName(),
            PEUnionCaseSymbol type => DocumentationCommentIdBuilder.GetTypeMemberId(type),
            PENamedTypeSymbol type => DocumentationCommentIdBuilder.GetTypeMemberId(type.GetTypeInfo().AsType()),
            PEMethodSymbol method => DocumentationCommentIdBuilder.GetMethodMemberId(method.ReflectionMethodBase),
            PEPropertySymbol property => DocumentationCommentIdBuilder.GetPropertyMemberId(property.GetPropertyInfo()),
            PEFieldSymbol field => DocumentationCommentIdBuilder.GetFieldMemberId(field.GetFieldInfo()),
            PEEventSymbol @event => DocumentationCommentIdBuilder.GetEventMemberId(@event.GetEventInfo()),
            _ => string.Empty
        };

        return memberId.Length > 0;
    }
}
