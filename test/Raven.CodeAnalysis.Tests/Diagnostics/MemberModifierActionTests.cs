using Raven.CodeAnalysis.Diagnostics;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis.Tests.Diagnostics;

[Trait("Target", "Shared")]
public sealed class MemberModifierActionTests
{
    private static readonly MetadataReference[] References = TargetFrameworkResolver
        .GetReferenceAssemblies(TargetFrameworkResolver.ResolveVersion("net11.0"))
        .Select(MetadataReference.CreateFromFile).ToArray();

    [Theory]
    [InlineData(true, "func Read() -> int => 1", "static func Read() -> int => 1")]
    [InlineData(true, "public func Read() -> int => 1", "public static func Read() -> int => 1")]
    [InlineData(true, "internal /* note */ func Read() -> int => 1", "internal /* note */ static func Read() -> int => 1")]
    [InlineData(true, "protected internal func Read() -> int => 1", "protected internal static func Read() -> int => 1")]
    [InlineData(false, "func Read() -> int => 1", "private func Read() -> int => 1")]
    [InlineData(false, "internal static func Read() -> int => 1", "private static func Read() -> int => 1")]
    [InlineData(false, "private protected func Read() -> int => 1", "private func Read() -> int => 1")]
    [InlineData(false, "protected internal func Read() -> int => 1", "private func Read() -> int => 1")]
    [InlineData(false, "protected /* note */ internal func Read() -> int => 1", null)]
    [InlineData(false, "field Read: int = 0", "private field Read: int = 0", "func Use() -> int => Read")]
    [InlineData(false, "event Read: System.Action?", "private event Read: System.Action?", "func Use(handler: System.Action) { Read += handler }")]
    public void ChangesOnlyTheRequestedModifier(bool makeStatic, string member, string? expected,
        string usage = "func Use() -> int => Read()")
    {
        if (makeStatic)
            usage = "";
        var source = "class C {\n    " + member + "\n    " + usage + "\n}";
        var workspace = new AdhocWorkspace();
        var document = workspace.CurrentSolution.AddProject("P").Projects.Single()
            .AddDocument("Main.rvn", SourceText.From(source));
        workspace.OpenSolution(document.Solution);
        var tree = document.SyntaxTree!;
        var compilation = Compilation.Create("Modifiers", [tree], References, new CompilationOptions(OutputKind.ConsoleApplication));
        DiagnosticAnalyzer analyzer = makeStatic ? new MemberCanBeStaticAnalyzer() : new MemberCanBePrivateAnalyzer();
        var result = analyzer.AnalyzeWithResult(compilation, tree, default);
        Assert.True(result.Succeeded);
        var diagnostic = Assert.Single(result.Diagnostics);
        CodeFixProvider provider = makeStatic ? new MemberCanBeStaticCodeFixProvider() : new MemberCanBePrivateCodeFixProvider();
        var fixes = workspace.GetCodeFixes(document.Project.Id, [provider], [diagnostic]);
        if (expected is null)
        {
            Assert.Empty(fixes);
            return;
        }

        var action = Assert.Single(fixes).Action;
        Assert.Equal(provider.GetType().Name, action.EquivalenceKey);
        var changed = action.GetChangedSolution(workspace.CurrentSolution).GetDocument(document.Id)!;
        Assert.Equal(source.Replace(member, expected), changed.Text.ToString());
        Assert.Empty(changed.SyntaxTree!.GetDiagnostics());
    }
}
