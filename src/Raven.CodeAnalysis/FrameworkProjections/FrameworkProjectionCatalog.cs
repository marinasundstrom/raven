using System.Collections.Immutable;
using System.Reflection;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal static class FrameworkProjectionCatalog
{
    private const string ResourceName = "Raven.CodeAnalysis.FrameworkProjections.standard.json";
    private static readonly Lazy<ImmutableArray<FrameworkProjectionDescriptor>> s_standard =
        new(LoadStandard, LazyThreadSafetyMode.ExecutionAndPublication);

    public static bool TryGetStandard(
        TypeSymbol receiverType,
        string memberName,
        out FrameworkProjectionDescriptor descriptor)
    {
        foreach (var candidate in s_standard.Value)
        {
            if (FrameworkProjectionResolver.MatchesReceiver(candidate, receiverType) &&
                string.Equals(candidate.MemberName, memberName, StringComparison.Ordinal))
            {
                descriptor = candidate;
                return true;
            }
        }

        descriptor = default!;
        return false;
    }

    public static ImmutableArray<MethodSymbol> GetStandardMethods(
        Compilation compilation,
        TypeSymbol receiverType,
        string? memberName = null)
        => ResolveStandardMethods(compilation, receiverType, memberName).Methods;

    public static FrameworkProjectionResolution ResolveStandardMethods(
        Compilation compilation, TypeSymbol receiverType, string? memberName = null)
        => FrameworkProjectionResolver.Resolve(new CompilationServices(compilation), s_standard.Value, receiverType, memberName);

    internal static bool IsProjectionAdapter(MethodSymbol method)
        => FrameworkProjectionResolver.IsProjectionAdapter(method);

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

    private static ImmutableArray<FrameworkProjectionDescriptor> LoadStandard()
    {
        using var stream = Assembly.GetExecutingAssembly().GetManifestResourceStream(ResourceName);
        if (stream is null)
            return ImmutableArray<FrameworkProjectionDescriptor>.Empty;

        return FrameworkProjectionCatalogReader.Read(stream);
    }
}
