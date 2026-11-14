using Raven.CodeAnalysis.Semantics.Tests;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.CodeGen;

[Trait("Target", "DotNet")]
public sealed class InitializerLambdaOwnershipTests : CompilationTestBase
{
    [Fact]
    public void SeparateInitializerLambdasKeepTheirOwnBodies()
    {
        var (compilation, _) = CreateCompilation("""
            import System.*
            class Box(value: int) {
                val First: Func<int> { get; } = () => value
                val Other: Func<int> { get; } = () => value + 1
            }
            public class Runner {
                static func Run() -> int {
                    let box = Box(42)
                    return box.First() + box.Other()
                }
            }
            """);
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        Assert.Equal(85, loaded.Assembly.GetType("Runner")!.GetMethod("Run")!.Invoke(null, null));
    }

    [Theory]
    [InlineData(false, false)]
    [InlineData(true, false)]
    [InlineData(false, true)]
    public void PrimaryParameterCaptureInInitializerRetainsLexicalType(bool generic, bool nested)
    {
        var declaration = generic ? "class Box<T>(value: T)" : "class Box(value: int)";
        var type = generic ? "T" : "int";
        var create = nested ? "Outer.Box(42)" : generic ? "Box<int>(42)" : "Box(42)";
        var containerStart = nested ? "class Outer {" : "";
        var containerEnd = nested ? "}" : "";
        var source = $$"""
            import System.*
            {{containerStart}}
            {{declaration}} {
                val Read: Func<{{type}}> { get; } = () => value
            }
            {{containerEnd}}
            public class Runner {
                static func Run() -> int => {{create}}.Read()
            }
            """;
        var (compilation, tree) = CreateCompilation(source);
        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        var syntax = tree.GetRoot().DescendantNodes().OfType<FunctionExpressionSyntax>().Single();
        var bound = Assert.IsType<BoundFunctionExpression>(compilation.GetSemanticModel(tree).GetBoundNode(syntax));
        Assert.Equal("Box", bound.Symbol.ContainingType?.Name);
        using var loaded = TestAssemblyLoader.LoadFromStream(image, compilation.References);
        Assert.Equal(42, loaded.Assembly.GetType("Runner")!.GetMethod("Run")!.Invoke(null, null));
    }
}
