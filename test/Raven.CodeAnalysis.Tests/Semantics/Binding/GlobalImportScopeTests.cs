using Raven.CodeAnalysis.Semantics.Tests;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public sealed class GlobalImportScopeTests : CompilationTestBase
{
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
