using System.Collections.Immutable;

namespace Raven.CodeAnalysis.Documentation;

internal sealed class DocumentationEmissionEntryCache(Func<bool, IEnumerable<DocumentationEmissionEntry>> collect)
{
    public Lazy<ImmutableArray<DocumentationEmissionEntry>> WithMarkdown { get; } = new(
        () => collect(true).ToImmutableArray(), LazyThreadSafetyMode.ExecutionAndPublication);

    public Lazy<ImmutableArray<DocumentationEmissionEntry>> WithoutMarkdown { get; } = new(
        () => collect(false).ToImmutableArray(), LazyThreadSafetyMode.ExecutionAndPublication);
}
