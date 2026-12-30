using System.Reflection;

using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Testing;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public sealed class NullableRelationalExecutionTests
{
    [Theory]
    [InlineData("<")]
    [InlineData(">")]
    [InlineData("<=")]
    [InlineData(">=")]
    public void NullableComparisonsMatchCSharpAndEvaluateBothOperandsOnce(string token)
    {
        var source = $$"""
            class Probe {
                static var Trace: int { get; set; } = 0
                static func Pair(left: int?, right: int?) -> bool => left {{token}} right
                static func Mixed(left: int?, right: int) -> bool => left {{token}} right
                static func Reverse(left: int, right: int?) -> bool => left {{token}} right
                static func Floating(left: double?, right: double?) -> bool => left {{token}} right
                static func Decimal(left: decimal?, right: decimal) -> bool => left {{token}} right
                static func Unsigned(left: uint?, right: uint) -> bool => left {{token}} right
                static func Promoted(left: long?, right: int) -> bool => left {{token}} right
                static func Left() -> int? { Trace = Trace * 10 + 1; return null }
                static func Right() -> int { Trace = Trace * 10 + 2; return 1 }
                static func Effects() -> bool => Left() {{token}} Right()
            }
            """;
        var references = TestMetadataReferences.Default;
        var compilation = Compilation.Create("NullableRelational", [SyntaxTree.ParseText(source)], references,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, references);
        var probe = loaded.Assembly.GetType("Probe")!;
        foreach (var left in new int?[] { null, -1, 0, 1 })
            foreach (var right in new int?[] { null, -1, 0, 1 })
            {
                Assert.Equal(Compare(left, right), Invoke("Pair", left, right));
                if (right.HasValue) Assert.Equal(Compare(left, right), Invoke("Mixed", left, right.Value));
                if (left.HasValue) Assert.Equal(Compare(left, right), Invoke("Reverse", left.Value, right));
            }
        foreach (var left in new double?[] { null, double.NaN, double.NegativeInfinity, 1, double.PositiveInfinity })
            foreach (var right in new double?[] { null, double.NaN, 1 })
                Assert.Equal(Compare(left, right), Invoke("Floating", left, right));
        Assert.False(Invoke("Decimal", null, 1m));
        Assert.Equal(Compare(2, 1), Invoke("Decimal", 2m, 1m));
        Assert.False(Invoke("Unsigned", null, 1u));
        Assert.Equal(Compare(2, 1), Invoke("Unsigned", uint.MaxValue, 1u));
        Assert.Equal(Compare(2, 1), Invoke("Promoted", long.MaxValue, 1));
        Assert.False(Invoke("Effects"));
        Assert.Equal(12, probe.GetProperty("Trace")!.GetValue(null));

        bool Invoke(string name, params object?[] args) => (bool)probe.GetMethod(name)!.Invoke(null, args)!;
        bool Compare(double? left, double? right) => token switch
        {
            "<" => left < right,
            ">" => left > right,
            "<=" => left <= right,
            ">=" => left >= right,
            _ => throw new InvalidOperationException()
        };
    }
}
