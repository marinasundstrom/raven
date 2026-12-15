using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public sealed class GlobalImportSnapshotTests
{
    [Fact]
    public void GlobalImportsPreserveSyntaxOrderDuplicatesAndOrdinalNamesWithoutBinding()
    {
        var first = SyntaxTree.ParseText("global { import A.*; import a.* } import Local.*");
        var second = SyntaxTree.ParseText("global { import A.* }");
        var compilation = Compilation.Create("imports", [first, second])
            .AddMacroSyntaxTrees(SyntaxTree.ParseText("global { import MacroOnly.* }"));
        var expected = new[] { first, second }
            .SelectMany(tree => tree.GetRoot().Members.OfType<GlobalImportBlockSyntax>())
            .SelectMany(block => block.Imports)
            .ToArray();

        Parallel.For(0, 8, _ =>
        {
            var actual = compilation.GlobalImportDirectives;
            Assert.Equal(3, actual.Length);
            for (var i = 0; i < expected.Length; i++)
            {
                // List traversal can recreate red wrappers; source identity is
                // the shared green node, syntax tree and span.
                Assert.Same(expected[i].Green, actual[i].Green);
                Assert.Same(expected[i].SyntaxTree, actual[i].SyntaxTree);
                Assert.Equal(expected[i].Span, actual[i].Span);
            }
            Assert.True(compilation.GlobalImportKeys.SetEquals(["A.*", "a.*"]));
        });

        Assert.False(compilation.SourceDeclarationsDeclared);
    }

    [Fact]
    public void AddingATreeDoesNotMutateThePreviousImportScope()
    {
        var original = Compilation.Create("imports", [SyntaxTree.ParseText("import Local.*")]);
        Assert.Empty(original.GlobalImportKeys);

        var updated = original.AddSyntaxTrees(SyntaxTree.ParseText("global { import System.* }"));
        Assert.Single(updated.GlobalImportDirectives);
        Assert.True(updated.GlobalImportKeys.SetEquals(["System.*"]));
        Assert.Empty(original.GlobalImportDirectives);
        Assert.Empty(original.GlobalImportKeys);
        Assert.False(original.SourceDeclarationsDeclared);
        Assert.False(updated.SourceDeclarationsDeclared);
    }
}
