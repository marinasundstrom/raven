using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public sealed class InheritedInterfaceDocumentTests
{
    [Theory]
    [InlineData("value.Name", "string")]
    [InlineData("value.Read()", "string")]
    [InlineData("value", "Root")]
    public void DocumentDiagnosticsResolveInheritedInterfaceMembersBeforeFullBinding(string expression, string result)
    {
        var consumer = SyntaxTree.ParseText($$"""
            static class Consumer {
                static func Use(value: Leaf) -> {{result}} => {{expression}}
            }
            """, path: "Consumer.rvn");
        var leaf = SyntaxTree.ParseText("interface Leaf : Middle {}", path: "Leaf.rvn");
        var middle = SyntaxTree.ParseText("interface Middle : Root {}", path: "Middle.rvn");
        var root = SyntaxTree.ParseText("""
            interface Root {
                val Name: string { get; }

                func Read() -> string
            }
            """, path: "Root.rvn");
        var unrelated = SyntaxTree.ParseText("class Other {}", path: "Other.rvn");
        var compilation = Compilation.Create("InterfaceDocuments", [consumer, leaf, middle, root, unrelated],
            TestMetadataReferences.Default, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));

        var document = compilation.GetDocumentDiagnostics(consumer);
        Assert.DoesNotContain(document, d => d.Severity == DiagnosticSeverity.Error);
        Assert.False(compilation.SourceDeclarationsComplete);
        Assert.False(compilation.GetSemanticModel(unrelated).MemberSignaturesDeclared);
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error);
    }
}
