using Raven.CodeAnalysis.Diagnostics;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis.Tests.Diagnostics;

[Trait("Target", "Shared")]
public sealed class InterfaceImplementationActionTests
{
    private const string Stub = " => throw System.NotImplementedException()";

    [Theory]
    [InlineData("\n")]
    [InlineData("\r\n")]
    [InlineData("\r")]
    public void AddsMembersInDeclarationOrderWithLocalLineBreaks(string newline)
    {
        const string prefix = """
interface Service {
    func Read(key: string) -> int
    val Name: string { get; }
    var Count: int { get; set; }
    val self[index: int]: string { get; }
}

class Worker : Service {
    // keep
""";
        const string members = """
    func Read(key: string) -> int => throw System.NotImplementedException()

    val Name: string => throw System.NotImplementedException()

    var Count: int {
        get => throw System.NotImplementedException()
        set => throw System.NotImplementedException()
    }

    val self[index: int]: string => throw System.NotImplementedException()
""";
        Check((prefix + "\n}").ReplaceLineEndings(newline),
            (prefix + "\n\n" + members + "\n}").ReplaceLineEndings(newline));
    }

    [Fact]
    public void MetadataMemberInInlineBody()
    {
        const string prefix = "import System.*\nclass Resource : IDisposable {";
        Check(prefix + "}", prefix + "\n    func Dispose() -> ()" + Stub + "\n}");
    }

    [Fact]
    public void IdenticalContractsNeedOnlyOneStub()
    {
        const string prefix = "interface A { func F() -> int }\ninterface B { func F() -> int }\nclass C : A, B {\n";
        Check(prefix + "}", prefix + "    func F() -> int" + Stub + "\n}");
    }

    [Fact]
    public void PreservesStaticAndGenericSignatures()
    {
        const string prefix = """
interface Factory<TSelf> {
    static func Create(value: int) -> TSelf
    func Convert<T>(value: T) -> string where T: class
}
class C : Factory<C> {
""";
        Check(prefix + "\n}", prefix + "\n    static func Create(value: int) -> C" + Stub +
            "\n\n    func Convert<T>(value: T) -> string where T: class" + Stub + "\n}");
    }

    [Fact]
    public void PreservesStaticProperty()
    {
        const string prefix = "interface A { static val Count: int { get; } }\nclass C : A {\n";
        Check(prefix + "}", prefix + "    static val Count: int" + Stub + "\n}");
    }

    private static void Check(string source, string expected)
    {
        var workspace = new AdhocWorkspace();
        var document = workspace.CurrentSolution.AddProject("P").Projects.Single()
            .WithCompilationOptions(new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddMetadataReference(MetadataReference.CreateFromFile(typeof(object).Assembly.Location))
            .AddDocument("Main.rvn", SourceText.From(source));
        workspace.OpenSolution(document.Solution);
        var compilation = document.GetSemanticModelAsync().GetAwaiter().GetResult()!.Compilation;
        var id = CompilerDiagnostics.TypeDoesNotImplementAbstractMember.Id;
        var diagnostics = compilation.GetDiagnostics().Where(d => d.Id == id).ToArray();
        Assert.NotEmpty(diagnostics);
        var fixes = workspace.GetCodeFixes(document.Project.Id, [new ImplementInterfaceMembersCodeFixProvider()], diagnostics);
        var action = Assert.Single(fixes).Action;
        Assert.Equal(nameof(ImplementInterfaceMembersCodeFixProvider), action.EquivalenceKey);
        var changed = action.GetChangedSolution(document.Solution).GetDocument(document.Id)!;
        Assert.Equal(expected, changed.Text.ToString());
        var updated = Compilation.Create("Updated", [changed.SyntaxTree!], compilation.References.ToArray(),
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        Assert.DoesNotContain(updated.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error || d.Id == id);
    }
}
