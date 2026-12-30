using System.Collections.Immutable;

namespace Raven.CodeAnalysis;

internal readonly record struct FrameworkProjectionResolution(
    ImmutableArray<MethodSymbol> Methods,
    ImmutableArray<FrameworkProjectionFailure> Failures)
{
    public static FrameworkProjectionResolution Empty { get; } = new([], []);
}

internal readonly record struct FrameworkProjectionFailure(string ProjectionId, string Reason);

internal sealed record FrameworkProjectionDescriptor(
    string Id,
    string ReceiverType,
    string MemberName,
    string SourceSignature,
    string ProjectedContainer,
    string ProjectedSignature,
    string Lowering,
    ImmutableArray<FrameworkProjectionException> Exceptions);

internal sealed record FrameworkProjectionException(string Type, string? Case, string? Behavior);

internal sealed class FrameworkProjectionCatalogFile
{
    public int Version { get; init; } = 0;
    public FrameworkProjectionCatalogEntry[]? Projections { get; init; } = null;
}

internal sealed class FrameworkProjectionCatalogEntry
{
    public string Id { get; init; } = string.Empty;
    public string ReceiverType { get; init; } = string.Empty;
    public string Source { get; init; } = string.Empty;
    public string ProjectedContainer { get; init; } = string.Empty;
    public string ProjectedSignature { get; init; } = string.Empty;
    public string Lowering { get; init; } = string.Empty;
    public FrameworkProjectionException[]? Exceptions { get; init; } = null;
}
