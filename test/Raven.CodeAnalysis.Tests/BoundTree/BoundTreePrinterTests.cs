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
    [InlineData(true)]
    [InlineData(false)]
    public void SharedErrorUsesTheNarrowestSourceAndItsBinder(bool invocationFirst)
    {
        var tree = SyntaxTree.ParseText("let n = unknown.Call(3)");
        var compilation = Compilation.Create("shared-error", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var invocation = tree.GetRoot().DescendantNodes().OfType<InvocationExpressionSyntax>().Single();
        var name = invocation.DescendantNodes().OfType<IdentifierNameSyntax>().First();
        var outer = new GlobalBinder(compilation);
        var inner = new GlobalBinder(compilation);
        var error = new BoundErrorExpression(compilation.ErrorTypeSymbol);
        var cache = new Dictionary<SyntaxNode, (Binder, BoundNode)>();
        if (invocationFirst)
            cache.Add(invocation, (outer, error));
        cache.Add(name, (inner, error));
        if (!invocationFirst)
            cache.Add(invocation, (outer, error));

        var mapping = BoundTreeProjection.BuildNodeToSyntaxMap(cache)[error];
        Assert.Same(name, mapping.Syntax);
        Assert.Same(inner, mapping.Binder);
    }

    [Theory]
    [InlineData(BoundTreeView.Original)]
    [InlineData(BoundTreeView.Lowered)]
    [InlineData(BoundTreeView.Both)]
    public void PrintsMethodBodiesInSourceOrder(BoundTreeView view)
    {
        var text = Print(view);
        Assert.False(text.Contains("\u001b[", StringComparison.Ordinal));
        Assert.Contains("BlockStatement", text);
        Assert.Contains("First", text);
        Assert.Contains("Second", text);
        Assert.True(text.IndexOf("First", StringComparison.Ordinal) < text.IndexOf("Second", StringComparison.Ordinal));
        Assert.Equal(view == BoundTreeView.Both, text.Contains("=== Lowered Bound Tree ===", StringComparison.Ordinal));
    }

    [Theory]
    [InlineData(true, false, false, "Statements: ReturnStatement")]
    [InlineData(true, false, true, "Statements[0]: ReturnStatement")]
    [InlineData(false, false, true, "[0]: ReturnStatement")]
    [InlineData(true, true, true, "[0]: ReturnStatement")]
    [InlineData(false, true, false, "ReturnStatement")]
    public void ChildLabelsReflectGroupingAndIndexOptions(bool names, bool group, bool indices, string label)
    {
        var text = Print(BoundTreeView.Original, names, group, indices);
        Assert.Contains(label, text);
        Assert.Equal(group, text.Contains("── Statements" + Environment.NewLine, StringComparison.Ordinal));
        Assert.Equal(2, text.Split("── " + label, StringSplitOptions.None).Length - 1);
    }

    [Theory]
    [InlineData(BoundTreeView.Original)]
    [InlineData(BoundTreeView.Lowered)]
    public void EmptyCompilationReportsNoPrintableRoots(BoundTreeView view)
    {
        Assert.Equal("<no bound nodes>" + Environment.NewLine, Print(view, source: ""));
    }

    [Theory]
    [InlineData(BoundTreeView.Original)]
    [InlineData(BoundTreeView.Lowered)]
    public void UnionIncludesSynthesizedRootsWithoutSourceBodies(BoundTreeView view)
    {
        var text = Print(view, source: "union Token { case Identifier(text: string); case End }");
        Assert.Contains("=== Synthesized Method Bodies ===", text);
        Assert.DoesNotContain("<no bound nodes>", text);
        var roots = text.Split(Environment.NewLine).Where(line => line.Contains("[SynthesizedMethod=")).ToArray();
        Assert.NotEmpty(roots);
        Assert.Equal(roots.Length, roots.Distinct().Count());
    }

    [Fact]
    public void BinderChainAndColorsAreOptionalWithoutChangingSyntaxDetails()
    {
        const string source = "class Example { func First() -> int { return 11 } }";
        var plain = Print(BoundTreeView.Original, source: source);
        Assert.Contains("BinderChain: #0 GlobalBinder", plain);
        Assert.Contains("MethodBinder (First)", plain);
        Assert.Contains("NumericLiteralExpression [(1, 46) - (1, 48)]", plain);
        Assert.Contains("Type=int, Value=11", plain);

        var colored = Print(BoundTreeView.Original, source: source, colorize: true);
        Assert.Contains("\u001b[", colored);
        Assert.Equal(plain, System.Text.RegularExpressions.Regex.Replace(colored, @"\x1b\[\d+m", ""));

        var withoutBinders = Print(BoundTreeView.Original, source: source, binders: false);
        Assert.DoesNotContain("Binder", withoutBinders);
        Assert.Contains("NumericLiteralExpression [(1, 46) - (1, 48)]", withoutBinders);
    }

    private static string Print(BoundTreeView view, bool names = false, bool group = false, bool indices = false,
        string? source = null, bool colorize = false, bool binders = true)
    {
        var tree = SyntaxTree.ParseText(source ?? """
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
            model.PrintBoundTree(names, group, indices, includeBinderInfo: binders, view: view, colorize: colorize);
        }
        finally
        {
            Console.SetOut(original);
            BoundTreePrinter.Colorize = originalColor;
        }

        return output.ToString();
    }
}
