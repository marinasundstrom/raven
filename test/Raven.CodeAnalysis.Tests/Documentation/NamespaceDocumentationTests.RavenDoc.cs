using Raven.CodeAnalysis.Documentation;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.Documentation;

public sealed partial class NamespaceDocumentationTests
{
    [Theory]
    [InlineData(false, "Namespace")]
    [InlineData(true, "Module")]
    [Trait("Profile", "documentation-e2e")]
    public void ModuleTerminologyRetainsAssemblyOwner(bool modules, string label)
    {
        var tree = SyntaxTree.ParseText("namespace Examples { public class Item {} }");
        var compilation = Compilation.Create("Package", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
        var output = Path.Combine(Path.GetTempPath(), "module-docs-" + Guid.NewGuid().ToString("N"));
        try
        {
            DocumentationGenerator.ProcessAssembly(compilation, compilation.Assembly, output,
                new DocumentationSiteOptions([], ModuleTerminology: modules));
            var html = File.ReadAllText(Path.Combine(output, "Examples/Item/index.html"));
            Assert.Contains($"<strong>{label}</strong>", html);
            Assert.Contains("<strong>Assembly</strong>", html);
            Assert.Contains(label + " overview", html);
            Assert.Contains("Package", html);
        }
        finally { if (Directory.Exists(output)) Directory.Delete(output, true); }
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    [Trait("Profile", "documentation-e2e")]
    public void NamespaceDocumentationRoundTripsThroughSidecarsAndRavenDoc(bool markdown)
    {
        var tree = SyntaxTree.ParseText("/// Namespace overview\nnamespace Samples\npublic class Widget { }",
            new ParseOptions { DocumentationMode = true, DocumentationFormat = DocumentationFormat.Markdown });
        var compilation = Compilation.Create("NamespaceDocs", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var root = Path.Combine(Path.GetTempPath(), "namespace-docs-" + Guid.NewGuid().ToString("N"));
        Directory.CreateDirectory(root);
        try
        {
            var assemblyPath = Path.Combine(root, "NamespaceDocs.dll");
            using (var stream = File.Create(assemblyPath))
                compilation.Emit(stream).Success.ShouldBeTrue();
            if (markdown) ExternalDocumentationEmitter.WriteMarkdownDocumentation(compilation, Path.Combine(root, "NamespaceDocs.docs"));
            else ExternalDocumentationEmitter.WriteXmlDocumentation(compilation, Path.Combine(root, "NamespaceDocs.xml"));
            var reference = MetadataReference.CreateFromFile(assemblyPath);
            var consumer = Compilation.Create("Consumer", syntaxTrees: [SyntaxTree.ParseText("/// Consumer namespace notes\nnamespace Samples\npublic class ConsumerType { }")], references: [.. TestMetadataReferences.Default, reference],
                options: new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
            var widget = consumer.GetTypeByMetadataName("Samples.Widget")!;
            widget.ContainingNamespace!.GetDocumentationComment()!.Content.ShouldContain("Namespace overview");
            consumer.GlobalNamespace.GetMembers("Samples").OfType<NamespaceSymbol>().Single()
                .GetDocumentationComment()!.Content.ShouldContain("Namespace overview");
            consumer.GlobalNamespace.GetMembers("Samples").OfType<NamespaceSymbol>().Single()
                .GetDocumentationComment()!.Content.ShouldContain("Consumer namespace notes");
            var content = Path.Combine(root, "content");
            Directory.CreateDirectory(content);
            File.WriteAllText(Path.Combine(content, "namespace.md"), "---\nuid: N:Samples\n---\nAdditional namespace guidance.");
            var output = Path.Combine(root, "site");
            DocumentationGenerator.ProcessAssembly(consumer, (AssemblySymbol)consumer.GetAssemblyOrModuleSymbol(reference)!, output,
                new DocumentationSiteOptions([], ApiContent: content));
            var html = File.ReadAllText(Path.Combine(output, "Samples/index.html"));
            html.ShouldContain("Namespace overview");
            html.ShouldContain("Additional namespace guidance");
        }
        finally { Directory.Delete(root, true); }
    }
}
