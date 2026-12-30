using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public sealed class ConversionCacheTests
{
    private readonly ConversionCache _cache = new();
    private readonly TypeSymbol _source = Named("Lib", "Example.Source");
    private readonly TypeSymbol _destination = Named("Lib", "Example.Target");
    private readonly Host _host = new();

    [Fact]
    public void NegativeAnswersAreCachedSeparatelyByDirectionAndOperatorPolicy()
    {
        Assert.False(Classify().Exists);
        _host.Result = new Conversion(isImplicit: true);
        Assert.True(Classify(includeUserDefined: false).Exists);
        Assert.True(_cache.Classify(_host, _destination, _source, true, true).Exists);
        Assert.False(Classify().Exists);
        Assert.True(Classify(includeUserDefined: false).Exists);
        Assert.Equal(3, _host.Calls);
    }

    [Fact]
    public void ProvisionalQueriesNeitherConsumeNorPublishResults()
    {
        Assert.False(Classify(canCache: false).Exists);
        _host.Result = new Conversion(isImplicit: true);
        Assert.True(Classify().Exists);
        _host.Result = Conversion.None;
        Assert.False(Classify(canCache: false).Exists);
        Assert.True(Classify().Exists);
        Assert.Equal(3, _host.Calls);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void TransparentAliasesDoNotShareEndpointFlags(bool sourceAlias)
    {
        var alias = Named("Lib", "Example.Alias");
        Set(alias, "get_IsAlias", true);
        Set(alias, "get_UnderlyingSymbol", sourceAlias ? _source : _destination);
        _host.Result = new Conversion(isImplicit: true, isAlias: true);
        Assert.True(_cache.Classify(_host, sourceAlias ? alias : _source, sourceAlias ? _destination : alias, true, true).IsAlias);
        _host.Result = new Conversion(isImplicit: true);
        Assert.False(Classify().IsAlias);
        Assert.Equal(2, _host.Calls);
    }

    [Fact]
    public void ReentrantClassificationReturnsTheFirstPublishedResult()
    {
        _host.Result = new Conversion(isImplicit: true);
        _host.BeforeReturn = () =>
        {
            _host.BeforeReturn = null;
            Assert.True(Classify().IsImplicit);
            _host.Result = Conversion.None;
        };

        Assert.True(Classify().IsImplicit);
        Assert.True(Classify().IsImplicit);
        Assert.Equal(2, _host.Calls);
    }

    private Conversion Classify(bool includeUserDefined = true, bool canCache = true) =>
        _cache.Classify(_host, _source, _destination, includeUserDefined, canCache);

    private sealed class Host : UncachedConversionServices
    {
        internal int Calls { get; private set; }
        internal Conversion Result { get; set; }
        internal Action? BeforeReturn { get; set; }

        public Conversion ClassifyUncached(TypeSymbol source, TypeSymbol destination, bool includeUserDefined)
        {
            Calls++;
            BeforeReturn?.Invoke();
            return Result;
        }
    }
}
