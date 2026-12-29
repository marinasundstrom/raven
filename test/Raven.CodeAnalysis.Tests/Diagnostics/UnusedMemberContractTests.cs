using Raven.CodeAnalysis.Diagnostics;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.Diagnostics;

[Trait("Target", "Shared")]
public sealed class UnusedMemberContractTests
{
    [Theory]
    [InlineData("class C { val Name: int = 0 }", OutputKind.ConsoleApplication, true)]
    [InlineData("class C { val Name: int = 0 }", OutputKind.DynamicallyLinkedLibrary, false)]
    [InlineData("struct C { internal val Name: int = 0 }", OutputKind.DynamicallyLinkedLibrary, true)]
    [InlineData("class C { private var Name: int = 0\n func Read() -> int => Name }", OutputKind.ConsoleApplication, false)]
    [InlineData("class C { private var Name: int = 0\n func Read() -> int => self.Name }", OutputKind.ConsoleApplication, false)]
    [InlineData("interface I { val Name: int }\nclass C : I { val Name: int = 0 }", OutputKind.ConsoleApplication, false)]
    [InlineData("open class B { virtual val Name: int { get { 1 } } }\nclass C : B { override val Name: int { get { 2 } } }", OutputKind.ConsoleApplication, false)]
    public void PropertyVisibilityAndContracts(string source, OutputKind kind, bool expected)
    {
        var tree = SyntaxTree.ParseText(source);
        var analyzer = new UnusedPropertyAnalyzer();
        var result = analyzer.AnalyzeWithResult(Create(kind, tree), null, default);
        Assert.True(result.Succeeded);
        Assert.True(analyzer.ConcurrentExecutionEnabled);
        if (!expected)
        {
            Assert.Empty(result.Diagnostics);
            return;
        }

        AssertUnused(Assert.Single(result.Diagnostics), tree, source.IndexOf("Name", StringComparison.Ordinal));
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void ReferencesInOtherTreesRespectSymbolIdentity(bool selectedTree)
    {
        var first = SyntaxTree.ParseText("class A { val Name: int = 0 }", path: "A.rvn");
        var second = SyntaxTree.ParseText("class B { val Name: int = 1 }", path: "B.rvn");
        var usage = SyntaxTree.ParseText("func Read(a: A) -> int => a.Name", path: "Read.rvn");
        var compilation = Create(OutputKind.ConsoleApplication, first, second, usage);
        var analyzer = new UnusedPropertyAnalyzer();
        if (selectedTree)
            Assert.Empty(analyzer.Analyze(compilation, first));

        var result = analyzer.AnalyzeWithResult(compilation, selectedTree ? second : null, default);
        Assert.True(result.Succeeded);
        AssertUnused(Assert.Single(result.Diagnostics), second, "class B { val ".Length);
    }

    [Fact]
    public void InterfaceMethodDoesNotHideUnrelatedOverload()
    {
        var tree = SyntaxTree.ParseText("""
            interface I {
                func Run(x: int) -> int
            }
            class C : I {
                func Run(x: int) -> int => x
                func Run(x: string) -> int => 0
            }
            """);
        var compilation = Create(OutputKind.DynamicallyLinkedLibrary, tree);
        var methods = compilation.GetTypeByMetadataName("C")!.GetMembers("Run").OfType<MethodSymbol>().ToArray();
        Assert.Equal(2, methods.Length);
        Assert.True(AnalyzerContractFacts.IsContractMethod(methods.Single(m => m.Parameters[0].Type.SpecialType == SpecialType.System_Int32)));
        Assert.False(AnalyzerContractFacts.IsContractMethod(methods.Single(m => m.Parameters[0].Type.SpecialType == SpecialType.System_String)));
    }

    [Fact]
    public void GenericOverloadIsNotTheNonGenericInterfaceMember()
    {
        var tree = SyntaxTree.ParseText("""
            interface I {
                func Run(x: int) -> int
            }
            class C : I {
                func Run(x: int) -> int => x
                func Run<T>(x: int) -> int => x
            }
            """);
        var compilation = Create(OutputKind.DynamicallyLinkedLibrary, tree);
        var methods = compilation.GetTypeByMetadataName("C")!.GetMembers("Run").OfType<MethodSymbol>().ToArray();
        Assert.Equal(2, methods.Length);
        Assert.True(AnalyzerContractFacts.IsContractMethod(methods.Single(m => m.Arity == 0)));
        Assert.False(AnalyzerContractFacts.IsContractMethod(methods.Single(m => m.Arity == 1)));
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void GenericInterfaceOverloadRequiresItsOwnInvocation(bool invoked)
    {
        var source = """
            interface I {
                func Run(x: int) -> int
            }
            class C : I {
                func Run(x: int) -> int => x
                func Run<T>(x: int) -> int => x
            }
            """;
        var declaration = SyntaxTree.ParseText(source, path: "C.rvn");
        var usage = SyntaxTree.ParseText(invoked ? "let result = C().Run<string>(1)" : "let result = C().Run(1)", path: "Usage.rvn");
        var compilation = Create(OutputKind.ConsoleApplication, declaration, usage);
        var analyzer = new UnusedMethodAnalyzer();
        var result = analyzer.AnalyzeWithResult(compilation, declaration, default);
        Assert.True(result.Succeeded);
        if (invoked)
        {
            Assert.Empty(result.Diagnostics);
            return;
        }

        var diagnostic = Assert.Single(result.Diagnostics);
        Assert.Equal("RAV9019", diagnostic.Id);
        Assert.Equal("Run", Assert.Single(diagnostic.GetMessageArgs()));
        Assert.Equal(source.IndexOf("Run<T>", StringComparison.Ordinal), diagnostic.Location.SourceSpan.Start);
    }

    [Theory]
    [InlineData("func Main() -> unit {\n func Helper() -> unit {}\n}", true)]
    [InlineData("func Main() -> unit {\n func Helper() -> unit {}\n Helper()\n}", false)]
    public void LocalFunctionsCarryUnnecessaryMarker(string source, bool unused)
    {
        var tree = SyntaxTree.ParseText(source);
        var analyzer = new UnusedMethodAnalyzer();
        var result = analyzer.AnalyzeWithResult(Create(OutputKind.ConsoleApplication, tree), null, default);
        Assert.True(result.Succeeded);
        if (unused)
        {
            var diagnostic = Assert.Single(result.Diagnostics);
            Assert.Equal("Helper", Assert.Single(diagnostic.GetMessageArgs()));
            Assert.Equal(bool.TrueString, diagnostic.Properties["Unnecessary"]);
        }
        else
        {
            Assert.Empty(result.Diagnostics);
        }
    }

    [Theory]
    [InlineData("class C { func Unused() -> unit {} }", OutputKind.DynamicallyLinkedLibrary, false)]
    [InlineData("class C { internal func Unused() -> unit {} }", OutputKind.DynamicallyLinkedLibrary, true)]
    [InlineData("class C { func Unused() -> unit {} }", OutputKind.ConsoleApplication, true)]
    [InlineData("class C { static func Main() -> unit {} }", OutputKind.ConsoleApplication, false)]
    public void MethodVisibilityAndEntryPoint(string source, OutputKind kind, bool expected)
    {
        var tree = SyntaxTree.ParseText(source);
        var result = new UnusedMethodAnalyzer().AnalyzeWithResult(Create(kind, tree), null, default);
        Assert.True(result.Succeeded);
        if (expected)
            Assert.Equal("Unused", Assert.Single(Assert.Single(result.Diagnostics).GetMessageArgs()));
        else
            Assert.Empty(result.Diagnostics);
    }

    [Fact]
    public void ConstructedReceiverUsesTheDeclaredPropertyAndMethod()
    {
        var tree = SyntaxTree.ParseText("""
            class Box<T>(val Item: T) {
                val Value: T => Item
                func Read() -> T => Item
            }
            func Inspect(box: Box<int>) -> int => box.Value + box.Read()
            """);
        var compilation = Create(OutputKind.ConsoleApplication, tree);
        Assert.Empty(new UnusedPropertyAnalyzer().Analyze(compilation));
        Assert.Empty(new UnusedMethodAnalyzer().Analyze(compilation));
    }

    private static Compilation Create(OutputKind kind, params SyntaxTree[] trees) =>
        Compilation.Create("Members", trees, [MetadataReference.CreateFromFile(typeof(object).Assembly.Location)],
            new CompilationOptions(kind));

    private static void AssertUnused(Diagnostic diagnostic, SyntaxTree tree, int start)
    {
        Assert.Equal("RAV9018", diagnostic.Id);
        Assert.Equal("Name", Assert.Single(diagnostic.GetMessageArgs()));
        Assert.Same(tree, diagnostic.Location.SourceTree);
        Assert.Equal(start, diagnostic.Location.SourceSpan.Start);
        Assert.Equal(4, diagnostic.Location.SourceSpan.Length);
    }
}
