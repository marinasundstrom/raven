using Raven.CodeAnalysis.Documentation;

namespace Raven.CodeAnalysis.Tests.Documentation;

[Trait("Target", "Shared")]
public sealed class DocumentationEntryCacheContractTests
{
    [Fact]
    public void ModesAreIndependentLazySnapshotsAndEnumerateOnce()
    {
        var requests = new List<bool>();
        var items = new List<DocumentationEmissionEntry> { Entry("T:First") };
        var enumerations = 0;
        IEnumerable<DocumentationEmissionEntry> Collect(bool markdown)
        {
            requests.Add(markdown);
            enumerations++;
            foreach (var item in items) yield return item;
        }
        var cache = new DocumentationEmissionEntryCache(Collect);
        Assert.Empty(requests);
        Assert.False(cache.WithMarkdown.IsValueCreated);
        Assert.False(cache.WithoutMarkdown.IsValueCreated);
        var first = cache.WithMarkdown.Value;
        Assert.Equal(new[] { true }, requests);
        items.Add(Entry("T:Second"));
        Assert.Single(cache.WithMarkdown.Value);
        Assert.True(first.Equals(cache.WithMarkdown.Value));
        Assert.False(cache.WithoutMarkdown.IsValueCreated);
        Assert.Equal(2, cache.WithoutMarkdown.Value.Length);
        Assert.Equal(new[] { true, false }, requests);
        Assert.Equal(2, enumerations);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void FactoryFailuresAreCachedPerMode(bool failingMode)
    {
        var calls = 0;
        var error = new InvalidOperationException("collection failed");
        var cache = new DocumentationEmissionEntryCache(markdown =>
        {
            Interlocked.Increment(ref calls);
            if (markdown == failingMode) throw error;
            return [Entry("T:Working")];
        });
        var failed = failingMode ? cache.WithMarkdown : cache.WithoutMarkdown;
        var successful = failingMode ? cache.WithoutMarkdown : cache.WithMarkdown;
        Assert.Same(error, Assert.Throws<InvalidOperationException>(() => failed.Value));
        Assert.Same(error, Assert.Throws<InvalidOperationException>(() => failed.Value));
        Assert.Equal(1, calls);
        Assert.False(failed.IsValueCreated);
        Assert.Single(successful.Value);
        Assert.Equal(2, calls);
    }

    [Fact]
    public void EnumerationFailuresDoNotPublishPartialSnapshotsOrRetry()
    {
        var enumerations = 0;
        IEnumerable<DocumentationEmissionEntry> Collect(bool markdown)
        {
            enumerations++;
            yield return Entry("T:Partial");
            throw new InvalidOperationException("enumeration failed");
        }
        var cache = new DocumentationEmissionEntryCache(Collect);
        Assert.Throws<InvalidOperationException>(() => cache.WithMarkdown.Value);
        Assert.Throws<InvalidOperationException>(() => cache.WithMarkdown.Value);
        Assert.Equal(1, enumerations);
        Assert.False(cache.WithMarkdown.IsValueCreated);
    }

    [Fact]
    public void ConcurrentReadersPublishOneSnapshotPerMode()
    {
        var withCalls = 0;
        var withoutCalls = 0;
        var cache = new DocumentationEmissionEntryCache(markdown =>
        {
            if (markdown) Interlocked.Increment(ref withCalls);
            else Interlocked.Increment(ref withoutCalls);
            Thread.Yield();
            return [Entry(markdown ? "T:With" : "T:Without")];
        });
        Parallel.For(0, 32, i =>
        {
            var with = i % 2 == 0;
            var entries = with ? cache.WithMarkdown.Value : cache.WithoutMarkdown.Value;
            Assert.Equal(with ? "T:With" : "T:Without", Assert.Single(entries).MemberId);
        });
        Assert.Equal(1, withCalls);
        Assert.Equal(1, withoutCalls);
    }

    [Fact]
    public void SeparateCachesDoNotShareFactoriesOrSnapshots()
    {
        var first = new DocumentationEmissionEntryCache(_ => [Entry("T:First")]);
        var second = new DocumentationEmissionEntryCache(_ => [Entry("T:Second")]);
        Assert.Equal("T:First", Assert.Single(first.WithMarkdown.Value).MemberId);
        Assert.Equal("T:Second", Assert.Single(second.WithMarkdown.Value).MemberId);
        Assert.False(first.WithoutMarkdown.IsValueCreated);
        Assert.False(second.WithoutMarkdown.IsValueCreated);
    }

    private static DocumentationEmissionEntry Entry(string id)
        => new(id, DocumentationComment.Create(DocumentationFormat.Markdown, "Docs"));
}
