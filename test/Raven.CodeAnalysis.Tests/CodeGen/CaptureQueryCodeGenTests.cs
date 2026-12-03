using System.Reflection;

using Raven.CodeAnalysis.Diagnostics;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.CodeGen;

[Trait("Target", "DotNet")]
public sealed class CaptureQueryCodeGenTests
{
    [Theory]
    [InlineData(false, "_items.Any(func(item) => item.IsModule)", "bool", true)]
    [InlineData(true, "_items.Any(func(item) => item.IsModule)", "bool", true)]
    [InlineData(false, "_items.All(func(item) => item.IsModule)", "bool", true)]
    [InlineData(true, "_items.All(func(item) => item.IsModule)", "bool", true)]
    [InlineData(false, "string.Join(\" & \", _items.Select(func(item) => item.Name))", "string", "item")]
    [InlineData(true, "string.Join(\" & \", _items.Select(func(item) => item.Name))", "string", "item")]
    public void CaptureQueriesPreserveContextuallyTypedGetterBodies(bool useAnalyzer, string body, string resultType, object expected)
    {
        var source = $$"""
            import System.*
            import System.Linq.*
            import System.Collections.Immutable.*

            interface Node {
                val IsModule: bool { get; }
                val Name: string { get; }
            }

            class Item : Node {
                val IsModule: bool => true
                val Name: string => "item"
            }

            partial class Probe : Node {
                private field _items: ImmutableArray<Node> = ImmutableArray.Create<Node>(Item())
                val IsModule: bool => _items.Any(func(item) => item.IsModule)
                val Name: string => string.Join(" & ", _items.Select(func(item) => item.Name))
                val Value: {{resultType}} => {{body}}

                static func Run() -> {{resultType}} {
                    let unused = 0
                    return Probe().Value
                }
            }
            """;
        var tree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create("CaptureQuery" + Guid.NewGuid().ToString("N"),
            [tree], TestMetadataReferences.Default, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        Assert.DoesNotContain(compilation.GetDiagnostics(), diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);

        if (useAnalyzer)
        {
            Assert.Contains(new UnusedLocalAnalyzer().Analyze(compilation), diagnostic => diagnostic.Id == "RAV9027");
        }
        else
        {
            var model = compilation.GetSemanticModel(tree);
            foreach (var lambda in tree.GetRoot().DescendantNodes().OfType<FunctionExpressionSyntax>())
            {
                Assert.Empty(model.GetCapturedVariables(lambda));
                Assert.Empty(model.GetCapturedVariables(lambda));
            }
        }

        using var image = new MemoryStream();
        var result = compilation.Emit(image);
        Assert.True(result.Success, string.Join(Environment.NewLine, result.Diagnostics));
        var assembly = Assembly.Load(image.ToArray());
        Assert.Equal(expected, assembly.GetType("Probe")!.GetMethod("Run")!.Invoke(null, null));
    }
}
