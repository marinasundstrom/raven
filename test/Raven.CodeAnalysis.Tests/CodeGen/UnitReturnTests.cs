using System;
using System.IO;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

public class UnitReturnTests
{
    [Fact, Trait("Target", "DotNet")]
    public void DotNet_EmbeddedUnitHasOneValueAndStableEquality()
    {
        var compilation = Compilation.Create("EmbeddedUnit",
            [SyntaxTree.ParseText("public class Example { static func Get() -> unit { return () } }")],
            TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary).WithEmbedCoreTypes(true));
        using var output = new MemoryStream();
        var result = compilation.Emit(output);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(output, compilation.References);
        var type = loaded.Assembly.GetType("System.Unit", throwOnError: true)!;
        Assert.True(type.IsValueType);
        var field = type.GetField("Value")!;
        Assert.True(field.IsStatic && field.IsInitOnly);
        var value = field.GetValue(null)!;
        var other = Activator.CreateInstance(type)!;
        Assert.Equal(value, other);
        Assert.True(Assert.IsType<bool>(type.GetMethod("Equals", [type])!.Invoke(value, [other])));
        Assert.False(value.Equals(null));
        Assert.False(value.Equals(new object()));
        Assert.Equal(value.GetHashCode(), other.GetHashCode());
        Assert.Equal("()", value.ToString());
    }

    [Fact]
    public void UnitMethod_ReturningUnitExpression_EmitsAndRuns()
    {
        var code = """
class Foo {
    public func Test() -> unit {
        return ()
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
        Assert.True(result.Success);

        using var loaded = TestAssemblyLoader.LoadFromStream(peStream, references);
        var assembly = loaded.Assembly;
        var type = assembly.GetType("Foo", true)!;
        var instance = Activator.CreateInstance(type)!;
        var method = type.GetMethod("Test")!;
        var value = method.Invoke(instance, Array.Empty<object>());
        Assert.Null(value);
    }
}
