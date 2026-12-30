using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public sealed class NumericPatternEmissionTests
{
    [Theory]
    [InlineData("< 2.0", true)]
    [InlineData("<= 1.0", true)]
    [InlineData("> 0.0", true)]
    [InlineData(">= 1.0", true)]
    [InlineData("..2.0", true)]
    [InlineData("..=1.0", true)]
    [InlineData("1.0..", true)]
    [InlineData("1.0..2.0", true)]
    [InlineData("0.0..1.0", false)]
    [InlineData("0.0..=1.0", true)]
    public void DotNetOrderedPatternsExcludeNaN(string pattern, bool atOne)
    {
        Check("double", pattern, (double.NaN, false), (1d, atOne));
    }

    [Fact]
    public void DotNetUnsignedRangeUsesUnsignedOrdering()
    {
        Check("uint", "..System.UInt32.MaxValue", (0u, true), (1u, true), (uint.MaxValue, false));
    }

    [Fact]
    public void DotNetNullableRangeChecksBothBounds()
    {
        Check("int?", "1..3", (null, false), (0, false), (1, true), (2, true), (3, false));
    }

    [Theory]
    [InlineData("> limit")]
    [InlineData("limit..")]
    [InlineData("..limit")]
    public void DotNetMissingEndpointNeverMatches(string pattern)
    {
        Check("int", pattern, (1, false), (0, false), (-1, false));
    }

    private static void Check(string input, string pattern, params (object? Value, bool Expected)[] cases)
    {
        var tree = SyntaxTree.ParseText($$"""
            public class Probe {
                static func Run(value: {{input}}, limit: int?) -> bool => value is {{pattern}}
            }
            """);
        var compilation = Compilation.Create("NumericPatterns", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        var run = loaded.Assembly.GetType("Probe")!.GetMethod("Run")!;
        foreach (var (value, expected) in cases)
            Assert.Equal(expected, run.Invoke(null, [value, null]));
    }
}
