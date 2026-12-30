using Raven.CodeAnalysis.Diagnostics;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.Diagnostics;

[Trait("Target", "Shared")]
public sealed class MemberDesignContractTests
{
    private static readonly MetadataReference[] References = TargetFrameworkResolver
        .GetReferenceAssemblies(TargetFrameworkResolver.ResolveVersion("net11.0"))
        .Select(MetadataReference.CreateFromFile).ToArray();

    [Theory]
    [InlineData("class C { func Read() -> int => 1 }", true)]
    [InlineData("struct C { func Read(x: int) -> int => x }", true)]
    [InlineData("class C { static func Read() -> int => 1 }", false)]
    [InlineData("class C { val X: int = 0\n func Read() -> int => X }", false)]
    [InlineData("class C { val X: int = 0\n func Read() -> int => self.X }", false)]
    [InlineData("class C { val X: int = 0\n func Read(other: C) -> int => other.X }", true)]
    [InlineData("class C(x: int) { func Read() -> int => x }", false)]
    [InlineData("class C(val X: int) { func Read() -> int => X }", false)]
    [InlineData("open class B { val X: int = 1 }\nclass C : B { func Read() -> int => X }", false)]
    [InlineData("open class B { val X: int = 1 }\nclass C : B { func Read() -> int => base.X }", false)]
    [InlineData("interface I { func Read() -> int }\nclass C : I { func Read() -> int => 1 }", false)]
    [InlineData("interface I { func Read() -> int }\nclass C : I { func Read() -> int => 1\n func Read<T>() -> int => 2 }", true)]
    public void StaticEligibility(string source, bool expected) =>
        Check(new MemberCanBeStaticAnalyzer(), "RAV9017", source, expected);

    [Theory]
    [InlineData("class C { func Read() -> int => 1\n func Use() -> int => Read() }", true)]
    [InlineData("class C { func Read() -> int => 1 }", false)]
    [InlineData("class C { private func Read() -> int => 1\n func Use() -> int => Read() }", false)]
    [InlineData("class C { func Read<T>() -> int => 1\n func Use() -> int => Read<int>() }", true)]
    [InlineData("class C { func Read() -> int => 1\n func Use() -> int => Read() }\nfunc ReadOther(c: C) -> int => c.Read()", false)]
    [InlineData("class C<T> { func Read() -> int => 1\n func Use() -> int => Read() }\nfunc Other(c: C<int>) -> int => c.Read()", false)]
    [InlineData("interface I { func Read() -> int }\nclass C : I { func Read() -> int => 1\n func Use() -> int => Read() }", false)]
    [InlineData("interface I { func Read() -> int }\nclass C : I { func Read() -> int => 1\n func Read<T>() -> int => 2\n func Use() -> int => Read<int>() }", true)]
    public void PrivateEligibility(string source, bool expected) =>
        Check(new MemberCanBePrivateAnalyzer(), "RAV9016", source, expected);

    [Theory]
    [InlineData("field Read: int = 0", "func Use() -> int => Read")]
    [InlineData("field Read: () -> int = () => 1", "func Use() -> int => Read()")]
    [InlineData("event Read: System.Action?", "func Use(handler: System.Action) { Read += handler }")]
    public void ReferencedFieldsAndEvents(string declaration, string usage) =>
        Check(new MemberCanBePrivateAnalyzer(), "RAV9016", $"class C {{ {declaration}\n {usage} }}", true);

    [Theory]
    [InlineData("public", OutputKind.ConsoleApplication, true, false)]
    [InlineData("public", OutputKind.ConsoleApplication, false, true)]
    [InlineData("public", OutputKind.DynamicallyLinkedLibrary, false, false)]
    [InlineData("internal", OutputKind.DynamicallyLinkedLibrary, false, true)]
    public void SelectedTreeStillChecksOtherFiles(string visibility, OutputKind kind, bool external, bool expected)
    {
        var owner = SyntaxTree.ParseText($"class C {{ {visibility} func Read() -> int => 1\n func Use() -> int => Read() }}", path: "C.rvn");
        var other = SyntaxTree.ParseText(external ? "func Other(c: C) -> int => c.Read()" : "class Other {}", path: "Other.rvn");
        var compilation = Compilation.Create("Design", [owner, other], References, new CompilationOptions(kind));
        var result = new MemberCanBePrivateAnalyzer().AnalyzeWithResult(compilation, owner, default);
        Assert.True(result.Succeeded);
        if (!expected)
        {
            Assert.Empty(result.Diagnostics);
            return;
        }

        var diagnostic = Assert.Single(result.Diagnostics);
        Assert.Same(owner, diagnostic.Location.SourceTree);
        Assert.Equal("Read", Assert.Single(diagnostic.GetMessageArgs()));
    }

    private static void Check(DiagnosticAnalyzer analyzer, string id, string source, bool expected)
    {
        var tree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create("Design", [tree], References, new CompilationOptions(OutputKind.ConsoleApplication));
        var result = analyzer.AnalyzeWithResult(compilation, tree, default);
        Assert.True(result.Succeeded);
        var diagnostics = result.Diagnostics.Where(d => Equals(Assert.Single(d.GetMessageArgs()), "Read"));
        if (!expected)
        {
            Assert.Empty(diagnostics);
            return;
        }

        var diagnostic = Assert.Single(diagnostics);
        Assert.Equal(id, diagnostic.Id);
        var declaration = source.LastIndexOf("func Read", StringComparison.Ordinal);
        var start = declaration < 0 ? source.IndexOf("Read", StringComparison.Ordinal) : declaration + "func ".Length;
        Assert.Equal(start, diagnostic.Location.SourceSpan.Start);
        Assert.Equal(4, diagnostic.Location.SourceSpan.Length);
    }
}
