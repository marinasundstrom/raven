using System;
using System.Collections.Generic;
using System.IO;
using System.Linq;

using Raven.CodeAnalysis.Syntax;

using Xunit;

namespace Raven.CodeAnalysis.Tests;

[Collection(nameof(BinderTreePrinterTests))]
[Trait("Target", "Shared")]
public sealed class BoundTreePrinterTests
{
    [Fact]
    public void RootsRespectBinderIdentityEqualSpansAndRepeatedNodes()
    {
        var tree = SyntaxTree.ParseText("1 + 2");
        var compilation = Compilation.Create("root-selection", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var binder = new GlobalBinder(compilation);
        var other = new GlobalBinder(compilation);
        var root = tree.GetRoot();
        var sum = root.DescendantNodes().OfType<InfixOperatorExpressionSyntax>().Single();
        Assert.Equal(root.Span, sum.Span);
        var first = new BoundBlockStatement([]);
        var second = new BoundBlockStatement([]);
        var hidden = new BoundBlockStatement([]);
        var nested = new BoundBlockStatement([]);
        var cache = new Dictionary<SyntaxNode, (Binder, BoundNode)>
        {
            [sum.Left] = (binder, hidden),
            [sum.Right] = (other, nested),
            [sum] = (binder, second),
            [root] = (binder, first)
        };

        var roots = BoundTreeProjection.GetSyntacticRootNodes(cache);
        Assert.Equal(3, roots.Count);
        Assert.Contains(roots, node => ReferenceEquals(node, first));
        Assert.Contains(roots, node => ReferenceEquals(node, second));
        Assert.Same(nested, roots[2]);

        cache[root] = (binder, second);
        roots = BoundTreeProjection.GetSyntacticRootNodes(cache);
        Assert.Equal(2, roots.Count);
        Assert.Same(second, roots[0]);
        Assert.Same(nested, roots[1]);
        Assert.Same(sum, BoundTreeProjection.BuildNodeToSyntaxMap(cache)[second].Syntax);
    }

    [Theory]
    [InlineData(BoundTreeView.Original)]
    [InlineData(BoundTreeView.Lowered)]
    [InlineData(BoundTreeView.Both)]
    public void PrintsMethodBodiesInSourceOrder(BoundTreeView view)
    {
        var tree = SyntaxTree.ParseText("""
            class Example {
                func First() -> int {
                    return 11
                }

                func Second() -> int {
                    return 22
                }
            }
            """);
        var compilation = Compilation.Create("bound-tree", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var model = compilation.GetSemanticModel(tree);
        var original = Console.Out;
        var originalColor = BoundTreePrinter.Colorize;
        using var output = new StringWriter();
        try
        {
            Console.SetOut(output);
            model.PrintBoundTree(view: view, colorize: false);
        }
        finally
        {
            Console.SetOut(original);
            BoundTreePrinter.Colorize = originalColor;
        }

        var text = output.ToString();
        Assert.False(text.Contains("\u001b[", StringComparison.Ordinal));
        Assert.Contains("BlockStatement", text);
        Assert.Contains("First", text);
        Assert.Contains("Second", text);
        Assert.True(text.IndexOf("First", StringComparison.Ordinal) < text.IndexOf("Second", StringComparison.Ordinal));
        Assert.Equal(view == BoundTreeView.Both, text.Contains("=== Lowered Bound Tree ===", StringComparison.Ordinal));
    }
}
