using System.Collections.Immutable;
using System.Diagnostics.CodeAnalysis;
using System.Reflection;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal static partial class FrameworkProjectionCatalog
{
    private const string ResourceName = "Raven.CodeAnalysis.FrameworkProjections.standard.json";
    private static readonly Lazy<ImmutableArray<FrameworkProjectionDescriptor>> s_standard =
        new(LoadStandard, LazyThreadSafetyMode.ExecutionAndPublication);

    public static bool TryGetStandard(
        TypeSymbol receiverType,
        string memberName,
        [NotNullWhen(true)] out FrameworkProjectionDescriptor? descriptor)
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

        descriptor = null;
        return false;
    }

    public static ImmutableArray<MethodSymbol> GetStandardMethods(
        FrameworkProjectionServices services,
        TypeSymbol receiverType,
        string? memberName = null)
        => ResolveStandardMethods(services, receiverType, memberName).Methods;

    public static FrameworkProjectionResolution ResolveStandardMethods(
        FrameworkProjectionServices services, TypeSymbol receiverType, string? memberName = null)
        => FrameworkProjectionResolver.Resolve(services, s_standard.Value, receiverType, memberName);

    internal static bool IsProjectionAdapter(MethodSymbol method)
        => FrameworkProjectionResolver.IsProjectionAdapter(method);

    private static ImmutableArray<FrameworkProjectionDescriptor> LoadStandard()
    {
        var stream = Assembly.GetExecutingAssembly().GetManifestResourceStream(ResourceName);
        if (stream is null)
            return ImmutableArray<FrameworkProjectionDescriptor>.Empty;

        using (stream)
            return FrameworkProjectionCatalogReader.Read(stream);
    }
}
