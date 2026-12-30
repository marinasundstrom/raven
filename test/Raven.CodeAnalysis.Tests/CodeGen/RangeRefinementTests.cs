using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

public class RangeRefinementTests
{
    [Fact, Trait("Target", "NeoCLR")]
    public void NeoClr_DerivedCompilationRegeneratesEachCompanionOnce()
    {
        var tree = SyntaxTree.ParseText("""
            module Example
            public type Percentage = int is 0..=100
            public type Reader = (value: int) -> int
            """);
        Assert.Empty(tree.GetDiagnostics());
        var compilation = Compilation.Create("Ranges", [tree], CompilationOptions.NeoCLR);
        var rebuilt = compilation.AddSyntaxTrees(SyntaxTree.ParseText("class Other {}"));

        Assert.Equal(3, compilation.SyntaxTrees.Length);
        Assert.Equal(4, rebuilt.SyntaxTrees.Length);
        Assert.Single(rebuilt.SyntaxTrees, t => t.FilePath.EndsWith(".range.g.rvn", StringComparison.Ordinal));
        Assert.Single(rebuilt.SyntaxTrees, t => t.FilePath.EndsWith(".callable.g.rvn", StringComparison.Ordinal));
    }

    [Fact, Trait("Target", "DotNet")]
    public void DotNet_DiagnosesRefinementWithoutGeneratingCompanions()
    {
        var tree = SyntaxTree.ParseText("public type Percentage = int is 0..=100");
        var compilation = Compilation.Create("Ranges", [tree], TestMetadataReferences.Default,
            CompilationOptions.DotNet.WithOutputKind(OutputKind.DynamicallyLinkedLibrary));

        Assert.Single(compilation.SyntaxTrees);
        Assert.Single(compilation.GetDiagnostics(tree), d => d.Id == "RAVX101");
    }
}
