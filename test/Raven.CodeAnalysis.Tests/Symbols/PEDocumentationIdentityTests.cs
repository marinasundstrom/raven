using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "DotNet")]
public sealed class PEDocumentationIdentityTests
{
    [Fact]
    public void ImportedMembersRetainTheirDocumentationIdentities()
    {
        var compilation = Compilation.Create("PEDocumentationIdentities",
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary)).AddReferences(TestMetadataReferences.Default);
        var text = Assert.IsType<PENamedTypeSymbol>(compilation.GetTypeByMetadataName("System.String"));
        Assert.Equal("T:System.String", text.DocumentationMemberId);
        Assert.Equal("F:System.String.Empty", Assert.Single(text.GetMembers("Empty").OfType<PEFieldSymbol>()).DocumentationMemberId);
        Assert.Equal("P:System.String.Length", Assert.Single(text.GetMembers("Length").OfType<PEPropertySymbol>()).DocumentationMemberId);
        var method = Assert.Single(text.GetMembers("ToString").OfType<PEMethodSymbol>().Where(member => member.Parameters.Length == 0));
        Assert.Equal("M:System.String.ToString", method.DocumentationMemberId);
        var domain = compilation.GetTypeByMetadataName("System.AppDomain")!;
        Assert.Equal("E:System.AppDomain.AssemblyLoad", Assert.Single(domain.GetMembers("AssemblyLoad").OfType<PEEventSymbol>()).DocumentationMemberId);
        Assert.Equal("N:System", Assert.IsType<PENamespaceSymbol>(text.ContainingNamespace).DocumentationMemberId);
        Assert.Null(text.DocumentationFallbackMemberId);
    }
}
