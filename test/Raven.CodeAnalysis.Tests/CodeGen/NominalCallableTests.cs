using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

public class NominalCallableTests
{
    [Fact, Trait("Target", "DotNet")]
    public void DotNet_DiagnosticIsScopedToTheAuthoredTree()
    {
        var tree = SyntaxTree.ParseText("public type Reader = (value: int) -> int");
        var other = SyntaxTree.ParseText("class Other {}");
        var compilation = Compilation.Create("Callables", [tree, other], TestMetadataReferences.Default,
            CompilationOptions.DotNet.WithOutputKind(OutputKind.DynamicallyLinkedLibrary));

        Assert.Equal(2, compilation.SyntaxTrees.Length);
        Assert.Single(compilation.GetDiagnostics(), d => d.Id == "RAV0480");
        Assert.Single(compilation.GetDiagnostics(tree), d => d.Id == "RAV0480");
        Assert.DoesNotContain(compilation.GetDiagnostics(other), d => d.Id == "RAV0480");
    }

    [Fact, Trait("Target", "Shared")]
    public void MissingArrowRecoversWithoutConsumingTheNextDeclaration()
    {
        var tree = SyntaxTree.ParseText("type Reader = (value: int)\nclass Next {}");
        var root = tree.GetRoot();
        Assert.NotEmpty(tree.GetDiagnostics());
        var declaration = Assert.IsType<NominalCallableDeclarationSyntax>(root.Members[0]);
        Assert.True(declaration.ReturnType.ArrowToken.IsMissing);
        Assert.IsType<ClassDeclarationSyntax>(root.Members[1]);
    }

    [Theory, Trait("Target", "NeoCLR")]
    [InlineData("type Reader = (value: int) -> int")]
    [InlineData("module Example { public type Reader<T> = (value: T) -> T where T: Number }")]
    public void NeoClr_RebuildingKeepsExactlyOneCompanion(string source)
    {
        var tree = SyntaxTree.ParseText(source);
        var declaration = Assert.Single(tree.GetRoot().DescendantNodes().OfType<NominalCallableDeclarationSyntax>());
        Assert.Empty(tree.GetDiagnostics());
        Assert.StartsWith("type Reader", Compilation.FormatNominalCallableSignature(declaration));
        var compilation = Compilation.Create("Callables", [tree], CompilationOptions.NeoCLR);
        var rebuilt = compilation.AddSyntaxTrees(SyntaxTree.ParseText("class Other {}"));
        Assert.Equal(2, compilation.SyntaxTrees.Length);
        Assert.Equal(3, rebuilt.SyntaxTrees.Length);
        var companion = Assert.Single(rebuilt.SyntaxTrees, t => t.FilePath.EndsWith(".callable.g.rvn", StringComparison.Ordinal));
        Assert.Empty(companion.GetDiagnostics());
        Assert.Single(companion.GetRoot().DescendantNodes().OfType<StructDeclarationSyntax>());
    }
}
