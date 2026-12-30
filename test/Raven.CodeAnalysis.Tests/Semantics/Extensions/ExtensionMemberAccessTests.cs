using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Tests;

namespace Raven.CodeAnalysis.Semantics.Tests;

public sealed class ExtensionMemberAccessTests
{
    [Theory, Trait("Target", "Shared")]
    [InlineData("private", "func Read() -> int => 1")]
    [InlineData("protected", "static func Read() -> int => 1")]
    [InlineData("private", "static val Read: int { get { return 1 } }")]
    [InlineData("protected", "val Read: int { get { return 1 } }")]
    [InlineData("private", "event Read: System.Action { add { } remove { } }")]
    [InlineData("fileprivate", "func Read() -> int => 1")]
    public void InvalidAccessReportsAtModifier(string modifier, string member)
    {
        var source = $"extension Helpers for int {{\n    {modifier} {member}\n}}";
        var tree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create("Extensions", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var error = Assert.Single(compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error));
        Assert.Equal("RAV0332", error.Id);
        Assert.Equal(modifier, tree.GetText().ToString(error.Location.SourceSpan));
    }

    [Theory, Trait("Target", "Shared")]
    [InlineData("", Accessibility.Public)]
    [InlineData("public", Accessibility.Public)]
    [InlineData("internal", Accessibility.Internal)]
    public void LegalAccessPreservesDeclaredVisibility(string modifier, Accessibility expected)
    {
        var tree = SyntaxTree.ParseText($$"""
            extension Helpers for int {
                {{modifier}} func Read() -> int => 1
                {{modifier}} static val Count: int { get { return 1 } }
                {{modifier}} event Changed: System.Action { add { } remove { } }
            }
            """);
        var compilation = Compilation.Create("Extensions", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        Assert.Empty(compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error));
        var model = compilation.GetSemanticModel(tree);
        var extension = tree.GetRoot().DescendantNodes().OfType<ExtensionDeclarationSyntax>().Single();
        Assert.Equal(3, extension.Members.Count);
        foreach (var member in extension.Members)
            Assert.Equal(expected, model.GetDeclaredSymbol(member)!.DeclaredAccessibility);
    }
}
