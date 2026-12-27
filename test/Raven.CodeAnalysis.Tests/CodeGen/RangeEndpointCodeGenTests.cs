using System.Reflection;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

public class RangeEndpointCodeGenTests
{
    [Fact]
    [Trait("Target", "DotNet")]
    public void DotNet_StoredRangesEvaluateEndpointsOnceInSourceOrder()
    {
        Assert.Equal(121224, Run("""
class Probe {
    private static var trace: int = 0

    private static func Mark(n: int) -> int {
        trace = trace * 10 + n
        return n
    }

    public static func Run() -> int {
        let values = [|10, 20, 30, 40|]
        let middle = Mark(1)..=^Mark(2)
        let first = ..=Mark(1)
        let last = ^Mark(2)..
        return trace * 100 + values[middle].Length * 10 + values[first].Length + values[last].Length
    }
}
"""));
    }

    [Theory]
    [InlineData("1..3", 250)]
    [InlineData("1..=2", 250)]
    [InlineData("^3..=^2", 250)]
    [InlineData("..=^1", 450)]
    [InlineData("..=0", 120)]
    public void StoredRangeAndSlice_PreserveEndpointMeaning(string range, int expected)
    {
        var source = $$"""
class Probe {
    public static func Run() -> int {
        let values = [|10, 20, 30, 40|]
        let selection = {{range}}
        let slice = values[selection]
        return slice.Length * 100 + slice[0] + slice[^1]
    }
}
""";
        Assert.Equal(expected, Run(source));
    }

    [Theory]
    [InlineData("..=^0", typeof(ArgumentOutOfRangeException))]
    [InlineData("..=-1", typeof(ArgumentOutOfRangeException))]
    [InlineData("..=2147483647", typeof(OverflowException))]
    public void InclusiveEnd_InvalidIndexCannotWrap(string range, Type exceptionType)
    {
        var source = $$"""
class Probe {
    public static func Run() -> int {
        let values = [|10, 20|]
        let slice = values[{{range}}]
        return slice.Length
    }
}
""";
        var error = Assert.Throws<TargetInvocationException>(() => Run(source));
        Assert.IsType(exceptionType, error.InnerException);
    }

    [Fact]
    public void LoopsCollectionsPatternsAndSlices_AgreeAtEnd()
    {
        var source = """
class Probe {
    public static func Run() -> int {
        var exclusiveCount = 0
        var inclusiveCount = 0
        for value in 1..3 { exclusiveCount += 1 }
        for value in 1..=3 { inclusiveCount += 1 }
        let exclusive: int[] = [1..3]
        let inclusive: int[] = [1..=3]
        let values = [|0, 1, 2, 3|]
        if exclusiveCount != 2 || inclusiveCount != 3 { return 1 }
        if exclusive.Length != 2 || inclusive.Length != 3 { return 2 }
        if values[1..3].Length != 2 || values[1..=3].Length != 3 { return 3 }
        if 3 is 1..3 { return 4 }
        if 3 is 1..=3 { return 42 }
        return 5
    }
}
""";
        Assert.Equal(42, Run(source));
    }

    [Theory]
    [InlineData("2147483646..=2147483647", 2)]
    [InlineData("2147483646..=2147483647 by 2", 1)]
    [InlineData("-2147483647..=-2147483648 by -1", 2)]
    [InlineData("0..=-2147483648 by -2147483648", 2)]
    [InlineData("9223372036854775806L..=9223372036854775807L", 2)]
    [InlineData("9223372036854775806L..=9223372036854775807L by 2L", 1)]
    [InlineData("-9223372036854775807L..=-9223372036854775808L by -1L", 2)]
    [InlineData("0L..=-9223372036854775808L by -9223372036854775808L", 2)]
    public void SignedIntegerIteration_StopsBeforeOverflow(string range, int expected)
    {
        var source = $$"""
class Probe {
    public static func Run() -> int {
        var count = 0
        for value in {{range}} {
            count += 1
            if count > 3 { return -1 }
            continue
        }
        return count
    }
}
""";
        Assert.Equal(expected, Run(source));
    }

    [Fact]
    public void IntegerComprehension_StopsBeforeOverflow()
    {
        Assert.Equal(2, Run("""
class Probe {
    public static func Run() -> int {
        let values: int[] = [for value in 2147483646..=2147483647 => value]
        return values.Length
    }
}
"""));
    }

    private static int Run(string source)
    {
        var references = TestMetadataReferences.Default;
        var compilation = Compilation.Create("range-endpoints", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(SyntaxTree.ParseText(source)).AddReferences(references);
        using var stream = new MemoryStream();
        var result = compilation.Emit(stream);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(stream, references);
        return (int)loaded.Assembly.GetType("Probe")!.GetMethod("Run")!.Invoke(null, null)!;
    }
}
