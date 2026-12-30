using Raven.CodeAnalysis.Documentation;
using Raven.CodeAnalysis.Semantics.Tests;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.Documentation;

public sealed partial class NamespaceDocumentationTests : CompilationTestBase
{
    [Theory]
    [Trait("Target", "Shared")]
    [InlineData(true)]
    [InlineData(false)]
    public void CompilationSidecarsKeepMarkdownPoliciesSeparate(bool includeFirst)
    {
        var tree = SyntaxTree.ParseText("/// Widget summary\npublic class Widget {}",
            new ParseOptions { DocumentationMode = true, DocumentationFormat = DocumentationFormat.Markdown });
        var compilation = Compilation.Create("WidgetDocs", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var root = Directory.CreateTempSubdirectory("widget-docs-");
        try
        {
            var path = Path.Combine(root.FullName, "Widget.dll");
            foreach (var include in new[] { includeFirst, !includeFirst, includeFirst })
            {
                var xml = ExternalDocumentationEmitter.WriteDocumentation(compilation, DocumentationFormat.Xml, path, include);
                var members = System.Xml.Linq.XDocument.Load(xml).Descendants("member");
                Assert.Equal(include, members.Any(member => (string?)member.Attribute("name") == "T:Widget"));
            }

            var docs = ExternalDocumentationEmitter.WriteDocumentation(compilation, DocumentationFormat.Markdown, path,
                includeMarkdownWhenEmittingXml: false);
            var file = Assert.Single(Directory.EnumerateFiles(docs, "*.md", SearchOption.AllDirectories));
            Assert.Contains("Widget summary", File.ReadAllText(file));
        }
        finally
        {
            root.Delete(recursive: true);
        }
    }

    [Theory]
    [Trait("Target", "DotNet")]
    [Trait("Layer", "documentation")]
    [InlineData("Samples")]
    [InlineData("")]
    public void DotNetAssemblyMemberSidecarsUseCarrierIds(string namespaceName)
        => VerifyAssemblyMemberSidecars(TargetPlatform.DotNet, "NamespaceMembers.", namespaceName);

    [Theory]
    [Trait("Target", "NeoCLR")]
    [Trait("Layer", "documentation")]
    [InlineData("Samples")]
    [InlineData("")]
    public void NeoClrAssemblyMemberSidecarsUseNamespaceIds(string namespaceName)
        => VerifyAssemblyMemberSidecars(TargetPlatform.NeoCLR, "", namespaceName);

    private static void VerifyAssemblyMemberSidecars(TargetPlatform target, string carrier, string namespaceName)
    {
        var declaration = namespaceName.Length == 0 ? "" : "namespace " + namespaceName + "\n";
        var owner = (namespaceName.Length == 0 ? "" : namespaceName + ".") + carrier;
        var tree = SyntaxTree.ParseText(declaration + "/// Function summary\npublic func Score(value: int) -> int { value }\n/// Generic summary\npublic func Identity<T>(value: T) -> T => value\n/// Constant summary\npublic const Scale: int = 2",
            new ParseOptions { DocumentationMode = true, DocumentationFormat = DocumentationFormat.Markdown });
        var options = new CompilationOptions(OutputKind.DynamicallyLinkedLibrary);
        var references = TestMetadataReferences.Default.ToArray();
        if (target == TargetPlatform.NeoCLR)
        {
            var corePath = references.OfType<PortableExecutableReference>()
                .Single(reference => Path.GetFileName(reference.FilePath) == "System.Runtime.dll").FilePath!;
            using var core = Mono.Cecil.AssemblyDefinition.ReadAssembly(corePath);
            core.Name.Name = "NeoCLR.CoreProbe";
            core.Name.PublicKey = [];
            using var image = new MemoryStream();
            core.Write(image);
            references = [.. references, MetadataReference.CreateFromImage(image.ToArray())];
            options = CompilationOptions.NeoCLR.WithOutputKind(OutputKind.DynamicallyLinkedLibrary)
                .WithRuntimeTypeOfContract(null);
        }
        var compilation = Compilation.Create("MemberDocs", [tree], references, options);
        Assert.DoesNotContain(compilation.GetDiagnostics(), diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);
        var root = Path.Combine(Path.GetTempPath(), "member-docs-" + Guid.NewGuid().ToString("N"));
        Directory.CreateDirectory(root);
        try
        {
            ExternalDocumentationEmitter.WriteXmlDocumentation(compilation, Path.Combine(root, "docs.xml"));
            ExternalDocumentationEmitter.WriteMarkdownDocumentation(compilation, Path.Combine(root, "docs.docs"));
            var xml = System.Xml.Linq.XDocument.Load(Path.Combine(root, "docs.xml"));
            var ids = xml.Descendants("member").Select(member => member.Attribute("name")!.Value).ToArray();
            ids.ShouldContain("M:" + owner + "Score(System.Int32)");
            ids.ShouldContain("F:" + owner + "Scale");
            ids.ShouldContain("M:" + owner + "Identity``1(``0)");
            var markdown = string.Join("\n", Directory.EnumerateFiles(Path.Combine(root, "docs.docs"), "*.md", SearchOption.AllDirectories).Select(File.ReadAllText));
            markdown.ShouldContain("xref: M:" + owner + "Score(System.Int32)");
            markdown.ShouldContain("xref: F:" + owner + "Scale");
            markdown.ShouldContain("Function summary");
            markdown.ShouldContain("Constant summary");
            markdown.ShouldContain("xref: M:" + owner + "Identity``1(``0)");
        }
        finally { Directory.Delete(root, true); }
    }

    [Theory]
    [InlineData(false, "Samples")]
    [InlineData(true, "Samples")]
    [InlineData(false, "System")]
    [InlineData(true, "System")]
    public void NamespaceCommentsSurviveColdQueriesAndSyntaxReplacement(bool blockScoped, string namespaceName)
    {
        var source = blockScoped
            ? "/// First overview\nnamespace Samples { public class Widget { } }"
            : "/// First overview\nnamespace Samples\npublic class Widget { }";
        source = source.Replace("Samples", namespaceName);
        var (compilation, tree) = CreateCompilation(source);
        var declaration = tree.GetRoot().DescendantNodes().OfType<BaseNamespaceDeclarationSyntax>().Single();
        var symbol = compilation.GetSemanticModel(tree).GetDeclaredSymbol(declaration).ShouldBeAssignableTo<NamespaceSymbol>();
        symbol.GetDocumentationComment()!.Content.ShouldContain("First overview");
        var replacement = SyntaxTree.ParseText(source.Replace("First overview", "Updated overview"), tree.Options);
        var updated = Compilation.Create("Updated", [replacement], TestMetadataReferences.Default, compilation.Options);
        var updatedDeclaration = replacement.GetRoot().DescendantNodes().OfType<BaseNamespaceDeclarationSyntax>().Single();
        var updatedSymbol = updated.GetSemanticModel(replacement).GetDeclaredSymbol(updatedDeclaration)!;
        updatedSymbol.GetDocumentationComment()!.Content.ShouldContain("Updated overview");
        symbol.GetDocumentationComment()!.Content.ShouldContain("First overview");
    }

    [Fact]
    public void SplitNamespaceCommentsMergeWithoutDocumentingImplicitParents()
    {
        var trees = new[]
        {
            SyntaxTree.ParseText("/// First part\nnamespace Samples.Docs\npublic class One { }"),
            SyntaxTree.ParseText("/// Second part\nnamespace Samples.Docs\npublic class Two { }")
        };
        var compilation = Compilation.Create("SplitDocs", trees, TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var symbol = compilation.GetTypeByMetadataName("Samples.Docs.One")!.ContainingNamespace!;
        symbol.GetDocumentationComment()!.Content.ShouldContain("First part");
        symbol.GetDocumentationComment()!.Content.ShouldContain("Second part");
        symbol.ContainingNamespace!.GetDocumentationComment().ShouldBeNull();
    }
}
