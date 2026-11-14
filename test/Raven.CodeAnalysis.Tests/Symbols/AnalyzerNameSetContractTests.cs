namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "Shared")]
public sealed class AnalyzerNameSetContractTests
{
    [Theory]
    [InlineData(null)]
    [InlineData("")]
    [InlineData("  ")]
    public void EmptyInputPreservesCaseInsensitiveComparer(string? input)
    {
        var result = AnalyzerOptionUtilities.ParseAnalyzerNameSet(input);
        Assert.Empty(result);
        Assert.True(result.Add("Name").Contains("name"));
    }

    [Fact]
    public void ParseAndFormatTrimDeduplicateAndSortNames()
    {
        var parsed = AnalyzerOptionUtilities.ParseAnalyzerNameSet(" Beta;alpha, BETA  gamma ");
        Assert.Equal(3, parsed.Count);
        Assert.True(parsed.Contains("ALPHA"));
        Assert.True(parsed.Contains("beta"));
        Assert.Equal("alpha;Beta;gamma", AnalyzerOptionUtilities.FormatAnalyzerNameSet(parsed));
        Assert.True(parsed.SetEquals(AnalyzerOptionUtilities.ParseAnalyzerNameSet(AnalyzerOptionUtilities.FormatAnalyzerNameSet(parsed))));
    }

    [Fact]
    public void EnumerableInputUsesSameNormalizationAndNullMeansEmpty()
    {
        Assert.Empty(AnalyzerOptionUtilities.ParseAnalyzerNameSet((IEnumerable<string>?)null));
        var parsed = AnalyzerOptionUtilities.ParseAnalyzerNameSet(new[] { " Name ", "NAME", "", " ", "Other" });
        Assert.Equal(2, parsed.Count);
        Assert.True(parsed.Contains("name"));
        Assert.True(parsed.Contains("OTHER"));
    }
}
