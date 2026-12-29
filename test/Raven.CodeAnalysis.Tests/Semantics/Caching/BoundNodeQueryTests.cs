using System;
using System.Linq;

using Raven.CodeAnalysis.Syntax;

using Xunit;

namespace Raven.CodeAnalysis.Tests.Semantics.Caching;

[Trait("Target", "Shared")]
public sealed class BoundNodeQueryTests
{
    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void QueryOrderPreservesOriginalAndLoweredViews(bool loweredFirst)
    {
        var tree = SyntaxTree.ParseText("""
            let value = 2
            match value {
                0 => return 1
                _ => return 2
            }
            """);
        var compilation = Compilation.Create("Views", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.ConsoleApplication));
        var model = compilation.GetSemanticModel(tree);
        var root = tree.GetRoot();
        var match = root.DescendantNodes().OfType<MatchStatementSyntax>().Single();
        var first = loweredFirst ? BoundTreeView.Lowered : BoundTreeView.Original;
        var second = loweredFirst ? BoundTreeView.Original : BoundTreeView.Lowered;

        var firstRoot = model.GetBoundNode(root, first);
        var secondRoot = model.GetBoundNode(root, second);
        Assert.Same(firstRoot, model.GetBoundNode(root, first));
        Assert.Same(secondRoot, model.GetBoundNode(root, second));
        Assert.Same(model.GetBoundNode(root), model.GetBoundNode(root, BoundTreeView.Original));
        Assert.Throws<ArgumentOutOfRangeException>(() => model.GetBoundNode(root, BoundTreeView.Both));

        var original = model.GetBoundNode(match, BoundTreeView.Original);
        var lowered = model.GetBoundNode(match, BoundTreeView.Lowered);
        Assert.NotSame(original, lowered);
        Assert.Same(original, model.GetBoundNode(match));
        Assert.Same(lowered, model.GetBoundNode(match, BoundTreeView.Lowered));
        Assert.Equal(match.Span, model.GetSyntax(original)!.Span);
    }
}
