using Raven.CodeAnalysis.Semantics.Tests;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public sealed class GlobalImportScopeTests : CompilationTestBase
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

        Assert.False(compilation.AreSourceDeclarationsDeclared);
    }

    [Fact]
    public void AddingGlobalImportsCreatesFreshFactsAndDiagnosticsForTheNewSnapshot()
    {
        var source = SyntaxTree.ParseText("namespace Demo { import System.*; class C {} }");
        var original = CreateCompilation(source, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        Assert.Empty(original.GlobalImportDirectives);
        Assert.DoesNotContain(original.GetDiagnostics(), IsRedundantImport);

        var prelude = SyntaxTree.ParseText("global { import System.* }", path: "Prelude.rvn");
        var updated = original.AddSyntaxTrees(prelude);
        Assert.Single(updated.GlobalImportDirectives);
        var diagnostic = Assert.Single(updated.GetDiagnostics().Where(IsRedundantImport));
        Assert.Same(source, diagnostic.Location.SourceTree);

        Assert.Empty(original.GlobalImportDirectives);
        Assert.Empty(original.GlobalImportKeys);
        Assert.DoesNotContain(original.GetDiagnostics(), IsRedundantImport);
    }

    private static bool IsRedundantImport(Diagnostic diagnostic)
        => diagnostic.Id == CompilerDiagnostics.ImportDirectiveRedundantWithGlobalImport.Id;
}
