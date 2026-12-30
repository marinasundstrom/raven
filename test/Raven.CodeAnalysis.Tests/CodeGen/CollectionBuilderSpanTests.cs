using System;
using System.IO;
using System.Linq;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public class CollectionBuilderSpanTests
{
    [Theory]
    [InlineData("", 0)]
    [InlineData("AccessorDeclaration(SyntaxKind.GetAccessorDeclaration)", 1)]
    [InlineData("AccessorDeclaration(SyntaxKind.GetAccessorDeclaration), AccessorDeclaration(SyntaxKind.SetAccessorDeclaration)", 2)]
    public void NonParamsSpanBuilderReceivesAllElements(string elements, int expected)
    {
        var compilation = CreateCompilation($"return AccessorList([{elements}]).Accessors.Count");
        AssertResult(compilation, expected);
    }

    [Theory]
    [InlineData("", 0)]
    [InlineData("first", 1)]
    [InlineData("first, second", 2)]
    [InlineData("first, ...more", 3)]
    public void ExpandedParamsUseSpanBuilder(string arguments, int expected)
    {
        var compilation = CreateCompilation($$"""
            let first = AccessorDeclaration(SyntaxKind.GetAccessorDeclaration)
            let second = AccessorDeclaration(SyntaxKind.SetAccessorDeclaration)
            let more: Microsoft.CodeAnalysis.CSharp.Syntax.AccessorDeclarationSyntax[] = [second, first]
            return Count({{arguments}})
            """, """
            static func Count(params items: Microsoft.CodeAnalysis.SyntaxList<Microsoft.CodeAnalysis.CSharp.Syntax.AccessorDeclarationSyntax>) -> int => items.Count
            """);
        AssertResult(compilation, expected);
    }

    [Theory]
    [InlineData("", 0)]
    [InlineData("4", 4)]
    [InlineData("4, 2", 42)]
    [InlineData("4, ...more", 42)]
    [InlineData("4, 2, 1, 3, 5", 42135)]
    public void ExpandedParamsPreserveOrderAcrossImmutableArrayFactories(string arguments, int expected)
    {
        var compilation = CreateCompilation($$"""
            let more: int[] = [2]
            return Digits({{arguments}})
            """, """
            static func Digits(params items: System.Collections.Immutable.ImmutableArray<int>) -> int {
                var digits = 0
                for item in items {
                    digits = digits * 10 + item
                }
                return digits
            }
            """);
        AssertResult(compilation, expected);
    }

    [Theory]
    [InlineData("Value(42)", 1)]
    [InlineData("Value(4), Value(2)", 2)]
    [InlineData("...more", 1)]
    public void ExpandedParamsAcceptSourceElementTypes(string arguments, int expected)
    {
        var compilation = CreateCompilation($$"""
            let more: Value[] = [Value(1)]
            return Count({{arguments}})
            """, """
            static func Count(params items: System.Collections.Immutable.ImmutableArray<Value>) -> int => items.Length
            """, "record class Value(Number: int)");
        AssertResult(compilation, expected);
    }

    [Theory]
    [InlineData("...more", 2)]
    [InlineData("1, ...more", 3)]
    public void SpreadDoesNotPassTheEntireArrayAsOneObject(string arguments, int expected)
    {
        var compilation = CreateCompilation($$"""
            let more: object[] = [4, 2]
            return Count({{arguments}})
            """, """
            static func Count(params items: System.Collections.Immutable.ImmutableArray<object>) -> int => items.Length
            """);
        AssertResult(compilation, expected);
    }

    private static void AssertResult(Compilation compilation, int expected)
    {
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        Assert.Equal(expected, loaded.Assembly.GetType("Probe")!.GetMethod("Run")!.Invoke(null, null));
    }

    [Fact]
    public void NonParamsSpanBuilderRejectsIncompatibleElement()
    {
        var compilation = CreateCompilation("return AccessorList([42]).Accessors.Count");
        Assert.Contains(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
    }

    private static Compilation CreateCompilation(string body, string members = "", string declarations = "")
    {
        var source = $$"""
            import Microsoft.CodeAnalysis.CSharp.*
            import Microsoft.CodeAnalysis.CSharp.SyntaxFactory.*
            {{declarations}}
            class Probe {
                {{members}}
                static func Run() -> int { {{body}} }
            }
            """;
        var references = TestMetadataReferences.Default.Concat([
            MetadataReference.CreateFromFile(typeof(Microsoft.CodeAnalysis.SyntaxNode).Assembly.Location),
            MetadataReference.CreateFromFile(typeof(Microsoft.CodeAnalysis.CSharp.CSharpSyntaxTree).Assembly.Location)]).ToArray();
        return Compilation.Create("SpanBuilder", [SyntaxTree.ParseText(source)], references,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
    }
}
