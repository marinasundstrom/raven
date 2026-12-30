using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public sealed class EnumComparisonTests
{
    [Theory]
    [InlineData("int", "-1", "1")]
    [InlineData("uint", "0", "2147483648")]
    [InlineData("long", "-1", "1")]
    [InlineData("ulong", "0", "9223372036854775808")]
    public void SourceEnumRelationalPatternsExecute(string underlyingType, string low, string high)
    {
        var tree = SyntaxTree.ParseText($$"""
            public enum Order : {{underlyingType}} { Low, High }
            public class Probe {
                static func Named(value: Order) -> bool => value is < Order.High or > Order.High
                static func Outside(value: Order, boundary: Order) -> bool => value is < boundary or > boundary
                static func Inclusive(value: Order, low: Order, high: Order) -> bool => value is >= low and <= high
                static func Strict(value: Order, low: Order, high: Order) -> bool => value is > low and < high
                static func Optional(value: Order?, low: Order, high: Order) -> bool => value is >= low and <= high
            }
            """);
        var compilation = Compilation.Create("EnumPatternComparison", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        var enumType = loaded.Assembly.GetType("Order")!;
        var probe = loaded.Assembly.GetType("Probe")!;
        var storageType = Enum.GetUnderlyingType(enumType);
        var lowValue = Enum.ToObject(enumType, Convert.ChangeType(low, storageType, System.Globalization.CultureInfo.InvariantCulture));
        var highValue = Enum.ToObject(enumType, Convert.ChangeType(high, storageType, System.Globalization.CultureInfo.InvariantCulture));
        Assert.Equal(true, probe.GetMethod("Named")!.Invoke(null, [Enum.Parse(enumType, "Low")]));
        Assert.Equal(false, probe.GetMethod("Named")!.Invoke(null, [Enum.Parse(enumType, "High")]));
        Assert.Equal(true, probe.GetMethod("Outside")!.Invoke(null, [lowValue, highValue]));
        Assert.Equal(false, probe.GetMethod("Outside")!.Invoke(null, [highValue, highValue]));
        Assert.Equal(false, probe.GetMethod("Optional")!.Invoke(null, [null, lowValue, highValue]));
        foreach (var value in new[] { lowValue, highValue })
        {
            Assert.Equal(true, probe.GetMethod("Inclusive")!.Invoke(null, [value, lowValue, highValue]));
            Assert.Equal(true, probe.GetMethod("Optional")!.Invoke(null, [value, lowValue, highValue]));
            Assert.Equal(false, probe.GetMethod("Strict")!.Invoke(null, [value, lowValue, highValue]));
        }
    }

    [Theory]
    [InlineData("byte")]
    [InlineData("int")]
    [InlineData("long")]
    [InlineData("ulong")]
    public void IntegerZeroConversionsAndFlagComparisonsExecute(string underlyingType)
    {
        var tree = SyntaxTree.ParseText($$"""
            public enum Flags : {{underlyingType}} { None, One }
            public class Probe {
                static func Accept(value: Flags) -> Flags => value
                static func Test() -> bool {
                    let zero: Flags = 0
                    let optional: Flags? = 0
                    return zero == Accept(0) && optional == zero &&
                        (Flags.One & zero) == 0 && 0 != Flags.One &&
                        zero == (long)0 && (1 - 1) == zero &&
                        zero == (nint)0 && zero == ((nint)1 - (nint)1) && zero == (nuint)0
                }
            }
            """);
        var compilation = Compilation.Create("EnumZeroExecution", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        Assert.Equal(true, loaded.Assembly.GetType("Probe")!.GetMethod("Test")!.Invoke(null, null));
    }

    [Theory]
    [InlineData("int", "-1", "1")]
    [InlineData("uint", "0", "2147483648")]
    [InlineData("long", "-1", "1")]
    [InlineData("ulong", "0", "9223372036854775808")]
    public void RelationalOperatorsUseUnderlyingSignedness(string underlyingType, string low, string high)
    {
        var tree = SyntaxTree.ParseText($$"""
            public enum Order : {{underlyingType}} { Low, High }
            public class Probe {
                static func Compare(low: Order, high: Order) -> bool =>
                    low < high && high > low &&
                    low <= high && high >= low &&
                    low <= low && high >= high &&
                    !(high < low) && !(low > high) &&
                    !(high <= low) && !(low >= high)
            }
            """);
        var compilation = Compilation.Create("EnumComparison", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        var enumType = loaded.Assembly.GetType("Order")!;
        var storageType = Enum.GetUnderlyingType(enumType);
        var lowValue = Enum.ToObject(enumType, Convert.ChangeType(low, storageType, System.Globalization.CultureInfo.InvariantCulture));
        var highValue = Enum.ToObject(enumType, Convert.ChangeType(high, storageType, System.Globalization.CultureInfo.InvariantCulture));
        Assert.Equal(true, loaded.Assembly.GetType("Probe")!.GetMethod("Compare")!.Invoke(null, [lowValue, highValue]));
    }
}
