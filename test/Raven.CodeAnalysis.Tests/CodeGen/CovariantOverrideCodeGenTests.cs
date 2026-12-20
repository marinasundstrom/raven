using System;
using System.IO;
using System.Linq;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "DotNet")]
public class CovariantOverrideCodeGenTests
{
    [Fact]
    public void DotNet_ImportedCovariantOverrideWinsWithWidenedParameterNullability()
    {
        const string library = """
            public open class Node {}
            public class Expr : Node {}
            public open class Visitor<T> {
                virtual func Visit(value: Expr) -> T { throw System.Exception() }
                func Visit(value: int) -> int => value
            }
            public open class Rewriter : Visitor<Node?> {
                override func Visit(value: Expr?) -> Expr? => value
            }
            """;
        const string consumer = """
            class Probe : Rewriter {
                func Explicit(receiver: Rewriter, value: Expr) -> Expr => receiver.Visit(value) ?? value
                func Implicit(value: Expr) -> Expr => Visit(value) ?? value
                func Other(receiver: Rewriter) -> int => receiver.Visit(42)
            }
            """;
        var options = new CompilationOptions(OutputKind.DynamicallyLinkedLibrary);
        var provider = Compilation.Create("Visitors", [SyntaxTree.ParseText(library)], TestMetadataReferences.Default, options);
        using var image = new MemoryStream();
        var result = provider.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));

        var compilation = Compilation.Create("Client", [SyntaxTree.ParseText(consumer)],
            [.. TestMetadataReferences.Default, MetadataReference.CreateFromImage(image.ToArray())], options);
        var errors = compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error);
        Assert.Empty(errors);
        var rewriter = compilation.GetTypeByMetadataName("Rewriter")!;
        Assert.True(rewriter.GetMembers("Visit").OfType<MethodSymbol>().Single().IsOverride);
    }

    [Fact]
    public void CovariantReturnPreservesDispatchAcrossThreeLevels()
    {
        const string source = """
            open class Root { virtual func Copy() -> Root { throw System.Exception("root") } }
            open class Middle : Root { override func Copy() -> Middle { throw System.Exception("middle") } }
            class Leaf : Middle { override func Copy() -> Leaf => self }
            class Probe {
                static func Run() -> bool {
                    let leaf = Leaf()
                    let root: Root = leaf
                    let middle: Middle = leaf
                    return System.Object.ReferenceEquals(root.Copy(), leaf) && System.Object.ReferenceEquals(middle.Copy(), leaf)
                }
            }
            """;
        var references = TestMetadataReferences.Default;
        var compilation = Compilation.Create("CovariantOverride", [SyntaxTree.ParseText(source)], references,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        Assert.True(!compilation.GetDiagnostics().Any(d => d.Severity == DiagnosticSeverity.Error),
            string.Join(Environment.NewLine, compilation.GetDiagnostics()));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, references);
        Assert.Equal(true, loaded.Assembly.GetType("Probe")!.GetMethod("Run")!.Invoke(null, null));
        var leaf = loaded.Assembly.GetType("Leaf")!;
        var method = leaf.GetMethod("Copy", System.Reflection.BindingFlags.Public | System.Reflection.BindingFlags.Instance | System.Reflection.BindingFlags.DeclaredOnly)!;
        Assert.Equal(leaf, method.ReturnType);
    }

    [Fact]
    public void ReadOnlyPropertyAndIndexerDispatchThroughBaseAndDerivedReceivers()
    {
        const string source = """
            open class Root {
                virtual val Current: Root? => null
                virtual val self[index: int]: Root? => null
            }
            class Leaf : Root {
                override val Current: Leaf => self
                override val self[index: int]: Leaf => self
            }
            class Probe {
                static func Run() -> bool {
                    let leaf = Leaf()
                    let root: Root = leaf
                    let current: Leaf = leaf.Current
                    let item: Leaf = leaf[1]
                    return System.Object.ReferenceEquals(root.Current, current) &&
                        System.Object.ReferenceEquals(root[1], item)
                }
            }
            """;
        var references = TestMetadataReferences.Default;
        var compilation = Compilation.Create("CovariantGetters", [SyntaxTree.ParseText(source)], references,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, references);
        Assert.Equal(true, loaded.Assembly.GetType("Probe")!.GetMethod("Run")!.Invoke(null, null));
    }

    [Theory]
    [InlineData("virtual var Value: Base { get; set; }", "override val Value: Derived => self")]
    [InlineData("virtual val Value: Base => self", "override var Value: Derived { get; set; }")]
    [InlineData("virtual val Value: Base => self", "override val Value: Derived? => null")]
    [InlineData("virtual val Value: Base => self", "override val Value: string => \"other\"")]
    public void InvalidGetterVarianceIsRejected(string inherited, string derived)
    {
        var source = $$"""
            open class Base { {{inherited}} }
            class Derived : Base { {{derived}} }
            """;
        var compilation = Compilation.Create("InvalidGetter", [SyntaxTree.ParseText(source)], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        Assert.Contains(compilation.GetDiagnostics(), d => d.Id == "RAV0307");
    }

    [Theory]
    [InlineData("int", "1")]
    [InlineData("string", "\"wrong\"")]
    [InlineData("Derived?", "null")]
    public void NonCovariantReturnIsRejected(string returnType, string expression)
    {
        var source = $$"""
            open class Base { virtual func Copy() -> Base => self }
            class Derived : Base { override func Copy() -> {{returnType}} => {{expression}} }
            """;
        var compilation = Compilation.Create("InvalidCovariantOverride", [SyntaxTree.ParseText(source)], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        Assert.Contains(compilation.GetDiagnostics(), d => d.Id == "RAV0307");
    }
}
