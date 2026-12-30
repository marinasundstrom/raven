using System;
using System.IO;
using System.Reflection;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

public class UserDefinedOperatorCodeGenTests
{
    [Fact, Trait("Target", "DotNet")]
    public void ExtensionOperator_DotNetUsesBothOperandsAndUnaryResult()
    {
        var tree = SyntaxTree.ParseText("""
            class Number(val Value: int) { }

            extension NumberOps for Number {
                static func +(left: int, right: Number) -> Number => Number(left + right.Value)
                static func -(value: Number) -> Number => Number(-value.Value)
            }

            class Probe {
                static func Run() -> int => (45 + -Number(3)).Value
            }
            """);
        var references = TestMetadataReferences.Default;
        var compilation = Compilation.Create("ExtensionOperators", [tree], references,
            CompilationOptions.DotNet.WithOutputKind(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, references);
        var probe = loaded.Assembly.GetType("Probe")!;
        Assert.Equal(42, probe.GetMethod("Run")!.Invoke(null, []));
    }

    [Fact]
    public void BinaryExpression_InvokesUserDefinedEqualityOperator()
    {
        var code = """
class Number {
    val Value: int

    init(value: int) {
        Value = value
    }

    static func ==(left: Number, right: Number) -> bool {
        return left.Value == right.Value
    }

    static func !=(left: Number, right: Number) -> bool {
        return !(left == right)
    }
}

class Runner {
    public func Equal() -> bool {
        return Number(1) == Number(1)
    }

    public func NotEqual() -> bool {
        return Number(1) != Number(1)
    }
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var references = TestMetadataReferences.Default;

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var type = loaded.Assembly.GetType("Runner", throwOnError: true)!;
        var instance = Activator.CreateInstance(type)!;
        var equal = type.GetMethod("Equal", BindingFlags.Instance | BindingFlags.Public)!;
        var notEqual = type.GetMethod("NotEqual", BindingFlags.Instance | BindingFlags.Public)!;

        Assert.True((bool)equal.Invoke(instance, Array.Empty<object>())!);
        Assert.False((bool)notEqual.Invoke(instance, Array.Empty<object>())!);
    }

    [Fact]
    public void BinaryExpression_InvokesMetadataValueTypeEqualityOperatorWithoutNullableConversion()
    {
        const string code = """
import Raven.CodeAnalysis.Text.*

class Runner {
    public func Equal() -> bool {
        return TextSpan(1, 2) == TextSpan(1, 2)
    }

    public func NotEqual() -> bool {
        return TextSpan(1, 2) != TextSpan(2, 1)
    }
}
""";
        var syntaxTree = SyntaxTree.ParseText(code);
        MetadataReference[] references =
        [
            .. TestMetadataReferences.Default,
            MetadataReference.CreateFromFile(typeof(Compilation).Assembly.Location)
        ];
        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        using var peStream = new MemoryStream();
        var result = compilation.Emit(peStream);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var type = loaded.Assembly.GetType("Runner", throwOnError: true)!;
        var instance = Activator.CreateInstance(type)!;

        Assert.True((bool)type.GetMethod("Equal")!.Invoke(instance, [])!);
        Assert.True((bool)type.GetMethod("NotEqual")!.Invoke(instance, [])!);
    }
    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    [Trait("Target", "DotNet")]
    public void MetadataEqualityOperator_ConvertsValueToNullableParameter(bool unequal)
    {
        var tree = SyntaxTree.ParseText("""
            import Raven.CodeAnalysis.Syntax.*
            class Probe {
                static func Equal(left: SyntaxToken, right: SyntaxToken) -> bool => left == right
                static func Different(left: SyntaxToken, right: SyntaxToken) -> bool => left != right
            }
            """);
        MetadataReference[] references = [.. TestMetadataReferences.Default,
            MetadataReference.CreateFromFile(typeof(Compilation).Assembly.Location)];
        var compilation = Compilation.Create("NullableOperator" + Guid.NewGuid().ToString("N"), [tree], references,
            CompilationOptions.DotNet.WithOutputKind(OutputKind.DynamicallyLinkedLibrary));
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join("; ", result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, references);
        var probe = loaded.Assembly.GetType("Probe")!;
        var left = SyntaxFactory.Identifier("left");
        var right = unequal ? SyntaxFactory.Identifier("right") : left;
        Assert.Equal(left == right, probe.GetMethod("Equal")!.Invoke(null, [left, right]));
        Assert.Equal(left != right, probe.GetMethod("Different")!.Invoke(null, [left, right]));
    }

}
