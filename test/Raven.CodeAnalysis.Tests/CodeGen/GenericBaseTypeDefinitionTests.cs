using System;
using System.IO;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public class GenericBaseTypeDefinitionTests
{
    [Theory]
    [InlineData("class", "open class")]
    [InlineData("interface", "interface")]
    public void NestedDeclarationBindsItsOwnAndEnclosingParameters(string kind, string baseKind)
    {
        var source = $$"""
            public {{baseKind}} Pair<A, B> {}
            public class Outer<T> {
                public {{kind}} Inner<U> : Pair<U, T> {}
            }
            """;
        var references = TestMetadataReferences.Default;
        var compilation = Compilation.Create("NestedGenericBases", [SyntaxTree.ParseText(source)], references,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));

        using var loaded = TestAssemblyLoader.LoadFromStream(image, references);
        var nested = loaded.Assembly.GetType("Outer`1+Inner`1", throwOnError: true)!;
        var closed = nested.MakeGenericType(typeof(string), typeof(int));
        var expected = loaded.Assembly.GetType("Pair`2", throwOnError: true)!.MakeGenericType(typeof(int), typeof(string));
        Assert.Equal(expected, closed.IsInterface ? Assert.Single(closed.GetInterfaces()) : closed.BaseType);
    }
}
