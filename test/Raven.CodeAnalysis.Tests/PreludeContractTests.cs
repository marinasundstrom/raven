using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public sealed class PreludeContractTests
{
    [Fact]
    public void DefaultSourceIsAConstantWithTheExpectedImports()
    {
        const string expected = """
            global {
                import System.*
                import System.Collections.*
                import System.Collections.Generic.*
                import System.IO.*
                import System.Linq.*
                import System.Net.Http.*
                import System.Threading.*
                import System.Threading.Tasks.*
                import System.Result.*
                import System.Optional.*
            }
            """;
        const string actual = RavenPrelude.DefaultSource;
        Assert.Equal(expected, actual);
        Assert.Equal(expected, RavenPrelude.CreateDefaultSourceText().ToString());
    }

    [Fact]
    public void DefaultSourceParsesAsAGlobalImportBlock()
    {
        var tree = SyntaxTree.ParseText(RavenPrelude.CreateDefaultSourceText());
        Assert.Empty(tree.GetDiagnostics());
        Assert.Equal(10, tree.GetRoot().DescendantNodes().OfType<ImportDirectiveSyntax>().Count());
    }

    [Fact]
    public void OptionalConventionPreservesSourceAndMetadataNames()
    {
        Assert.Equal("Optional", OptionalFacts.TypeName);
        Assert.Equal("System.Optional", OptionalFacts.QualifiedTypeName);
        Assert.Equal("System.Optional`1", OptionalFacts.MetadataName);
        Assert.Equal("Some", OptionalFacts.SomeCaseName);
        Assert.Equal("None", OptionalFacts.NoneCaseName);
    }
}
