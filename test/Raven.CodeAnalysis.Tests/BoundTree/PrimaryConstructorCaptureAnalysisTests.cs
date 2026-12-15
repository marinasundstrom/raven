using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class PrimaryConstructorCaptureAnalysisTests
{
    [Theory]
    [InlineData("val Length: int { get; } = text.Length", false)]
    [InlineData("private field _length: int = text.Length", false)]
    [InlineData("val Length: int => text.Length", true)]
    [InlineData("val Length: int { get { let n = text.Length\n return n } }", true)]
    [InlineData("func Get() -> string => text", true)]
    [InlineData("func Get() -> string => \"text\"", false)]
    public void SeparatesConstructorReadsFromMemberReads(string member, bool requiresStorage)
    {
        var tree = SyntaxTree.ParseText("class Item(text: string) {\n" + member + "\n}");
        Assert.DoesNotContain(tree.GetDiagnostics(), diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);
        var declaration = tree.GetRoot().DescendantNodes().OfType<ClassDeclarationSyntax>().Single();
        var candidates = new HashSet<string>(StringComparer.Ordinal) { "text", "unused" };
        PrimaryConstructorCaptureAnalysis.InspectMember(Assert.Single(declaration.Members).Green, candidates);
        Assert.Equal(requiresStorage, !candidates.Contains("text"));
        Assert.Contains("unused", candidates);
    }
}
