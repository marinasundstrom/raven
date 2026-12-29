using Raven.CodeAnalysis.Macros;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.Macros;

[Trait("Target", "DotNet")]
public sealed class MacroContractsReferenceTests
{
    private static Compilation Partition(params MetadataReference[] references)
        => Compilation.Create("Mixed", [], references, CompilationOptions.DotNet)
            .AddSyntaxTreesWithLocalMacros(SyntaxTree.ParseText("""
                public macro Quote(context: TokenTreeMacroContext) {
                    expand context
                }

                class Helper {}
                """));

    [Fact]
    public void MixedSourceAddsHostContractsWhenMissing()
    {
        var file = Assert.IsType<PortableExecutableReference>(Assert.Single(Partition().References));
        Assert.Equal(typeof(IMacroDefinition).Assembly.Location, file.FilePath);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void MixedSourceChecksTheAssemblyIdentityBeforeAddingHostContracts(bool copyContracts)
    {
        var path = typeof(IMacroDefinition).Assembly.Location;
        var directory = Directory.CreateTempSubdirectory();
        try
        {
            var copy = Path.Combine(directory.FullName, Path.GetFileName(path));
            File.Copy(copyContracts ? path : typeof(MacroContractsReferenceTests).Assembly.Location, copy);
            var reference = MetadataReference.CreateFromFile(copy);
            var references = Partition(reference).References.ToArray();
            Assert.Same(reference, references[0]);
            if (copyContracts)
            {
                Assert.Single(references);
            }
            else
            {
                Assert.Equal(2, references.Length);
                Assert.Equal(path, Assert.IsType<PortableExecutableReference>(references[1]).FilePath);
            }
        }
        finally
        {
            directory.Delete(recursive: true);
        }
    }
}
