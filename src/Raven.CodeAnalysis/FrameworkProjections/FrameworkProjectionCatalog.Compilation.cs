using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal static partial class FrameworkProjectionCatalog
{
    public static ImmutableArray<MethodSymbol> GetStandardMethods(
        Compilation compilation, TypeSymbol receiverType, string? memberName = null)
        => GetStandardMethods(new CompilationServices(compilation), receiverType, memberName);

    public static FrameworkProjectionResolution ResolveStandardMethods(
        Compilation compilation, TypeSymbol receiverType, string? memberName = null)
        => ResolveStandardMethods(new CompilationServices(compilation), receiverType, memberName);

    private sealed class CompilationServices(Compilation compilation) : FrameworkProjectionServices
    {
        public NamedTypeSymbol? GetTypeByMetadataName(string name) => compilation.GetTypeByMetadataName(name);

        public bool HasExactSourceSignature(NamedTypeSymbol receiverType, string expectedSignature)
            => receiverType.GetMembers().OfType<PEMethodSymbol>().Any(method => string.Equals(
                FrameworkProjectionSignatures.GetSignature(method.GetMethodBase(), includeContainingType: true),
                expectedSignature, StringComparison.Ordinal));

        public bool HasExactProjectedSignature(MethodSymbol method, string expectedSignature)
            => method is PEMethodSymbol peMethod && string.Equals(
                FrameworkProjectionSignatures.GetSignature(peMethod.GetMethodBase(), includeContainingType: false),
                expectedSignature, StringComparison.Ordinal);
    }

}
