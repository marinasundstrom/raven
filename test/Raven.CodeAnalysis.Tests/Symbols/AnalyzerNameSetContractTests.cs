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

    [Theory]
    [InlineData("*", null, true)]
    [InlineData("ALL", null, true)]
    [InlineData("category:Style", "style", true)]
    [InlineData("category:Style", "Usage", false)]
    [InlineData("category:Style", null, false)]
    [InlineData("", null, false)]
    public void WildcardsAndCategoriesOnlyEnableAnalyzers(string setting, string? category, bool expected)
    {
        var names = AnalyzerOptionUtilities.ParseAnalyzerNameSet(setting);
        Assert.Equal(expected, AnalyzerOptionUtilities.IsAnalyzerEnabled(GetType(), names, category));
        Assert.False(AnalyzerOptionUtilities.IsAnalyzerDisabled(GetType(), names));
    }

    [Fact]
    public void SimpleAndQualifiedNamesApplyInBothDirections()
    {
        var type = GetType();
        foreach (var name in new[] { type.Name, type.FullName! })
        {
            var names = AnalyzerOptionUtilities.ParseAnalyzerNameSet(name.ToLowerInvariant());
            Assert.True(AnalyzerOptionUtilities.IsAnalyzerEnabled(type, names));
            Assert.True(AnalyzerOptionUtilities.IsAnalyzerDisabled(type, names));
        }
    }

    [Theory]
    [InlineData(typeof(UnusedLocalAnalyzer), true)]
    [InlineData(typeof(UnusedParameterAnalyzer), true)]
    [InlineData(typeof(AnalyzerNameSetContractTests), false)]
    public void LegacyUnusedVariableNameSelectsBothSplitAnalyzers(Type type, bool expected)
    {
        var names = AnalyzerOptionUtilities.ParseAnalyzerNameSet("unusedvariableanalyzer");
        Assert.Equal(expected, AnalyzerOptionUtilities.IsAnalyzerEnabled(type, names));
        Assert.Equal(expected, AnalyzerOptionUtilities.IsAnalyzerDisabled(type, names));
    }

    // Selection uses the simple type name independently of the analyzer assembly.
    private sealed class UnusedLocalAnalyzer;
    private sealed class UnusedParameterAnalyzer;
}
