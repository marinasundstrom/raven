using System;
using System.IO;
using System.Reflection;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

public sealed class ConstantPatternCodeGenTests
{
    [Theory]
    [Trait("Target", "DotNet")]
    [InlineData("long?", 42L, 4294967338L)]
    [InlineData("double", 42d, 42.5d)]
    [InlineData("float", 42f, 42.5f)]
    public void DotNetIntegerLiteralUsesSubjectRepresentation(string type, object equal, object different)
        => Check(type, "42", equal, different);

    [Theory]
    [Trait("Target", "DotNet")]
    [InlineData("nint")]
    [InlineData("nint?")]
    [InlineData("nuint")]
    [InlineData("nuint?")]
    public void DotNetIntegerLiteralMatchesNativeWidth(string type)
    {
        var different = IntPtr.Size == 8 ? 4294967338L : 43L;
        if (type.StartsWith("nuint", StringComparison.Ordinal))
            Check(type, "42", (nuint)42, (nuint)different);
        else
            Check(type, "42", (nint)42, (nint)different);
    }

    [Fact]
    [Trait("Target", "DotNet")]
    public void DotNetIntegerLiteralMatchesDecimalByValue()
        => Check("decimal", "42", 42.00m, 42.01m);

    [Theory]
    [Trait("Target", "DotNet")]
    [InlineData("double", "System.Double.NaN", double.NaN, 0d)]
    [InlineData("double?", "System.Double.NaN", double.NaN, 1d)]
    [InlineData("float", "System.Single.NaN", float.NaN, 0f)]
    [InlineData("object?", "System.Double.NaN", double.NaN, float.NaN)]
    public void DotNetNaNConstantMatchesOnlyNaNOfTheExpectedType(string type, string pattern, object equal, object different)
        => Check(type, pattern, equal, different);

    private static void Check(string type, string pattern, object equal, object different)
    {
        var tree = SyntaxTree.ParseText($$"""
            public class Consumer {
                static func Read(value: {{type}}) -> bool => value is {{pattern}}
            }
            """);
        var compilation = Compilation.Create("ConstantPattern", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var stream = new MemoryStream();
        var emitted = compilation.Emit(stream);
        Assert.True(emitted.Success, string.Join(Environment.NewLine, emitted.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(stream, compilation.References);
        var read = loaded.Assembly.GetType("Consumer")!.GetMethod("Read")!;
        Assert.Equal(true, read.Invoke(null, [equal]));
        Assert.Equal(false, read.Invoke(null, [different]));
        if (type.EndsWith('?'))
            Assert.Equal(false, read.Invoke(null, [null]));
    }

    [Theory]
    [InlineData(42L, true)]
    [InlineData(-42L, false)]
    [InlineData(4294967338L, false)]
    public void Int64SubjectMatchesInt32LiteralAtFullWidth(long input, bool expected)
    {
        var tree = SyntaxTree.ParseText("public static class Consumer { public static func Read(value: long) -> bool => value is 42 }");
        var compilation = Compilation.Create("WideConstant" + Guid.NewGuid().ToString("N"),
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary)).AddSyntaxTrees(tree).AddReferences(TestMetadataReferences.Default);
        using var stream = new MemoryStream();
        var emitted = compilation.Emit(stream);
        Assert.True(emitted.Success, string.Join(Environment.NewLine, emitted.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(stream, TestMetadataReferences.Default);
        Assert.Equal(expected, loaded.Assembly.GetType("Consumer")!.GetMethod("Read")!.Invoke(null, [input]));
    }

    [Fact]
    public void MetadataConstantMemberPattern_MatchesExactValue()
    {
        const string code = """
import System.*

class Program {
    public static func Run() -> bool {
        return Math.PI is Math.PI &&
            (2.0 is Math.PI) == false
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var compilation = Compilation.Create("metadata_constant_member_pattern", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(TestMetadataReferences.Default);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);

        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, TestMetadataReferences.Default);
        var type = loaded.Assembly.GetType("Program", throwOnError: true)!;
        var run = type.GetMethod("Run", BindingFlags.Public | BindingFlags.Static)!;
        var value = (bool)run.Invoke(null, Array.Empty<object>())!;

        Assert.True(value);
    }
}
