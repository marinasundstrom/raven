using Raven.CodeAnalysis.Diagnostics;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.Diagnostics;

[Trait("Target", "Shared")]
public sealed class BuiltInSyntaxAnalyzerContractTests
{
    [Theory]
    [InlineData("func Test() { return 1 }", "int")]
    [InlineData("func Test() => 1", "int")]
    [InlineData("class C { func Test() => 1 }", "int")]
    [InlineData("class C { func Test() { return 1 } }", "int")]
    [InlineData("class C { func Test(flag: bool) { if flag { return 1 } else { return true } } }", "ValueType")]
    [InlineData("class C { func Test(flag: bool) { if flag { return 1 } else { return \"x\" } } }", "object")]
    [InlineData("func Test() -> int { return 1 }", null)]
    [InlineData("class C { func Test() -> int => 1 }", null)]
    [InlineData("class C { func Test() { return () } }", null)]
    [InlineData("class C { var count: int = 0\n func Test() { count = 1 } }", null)]
    [InlineData("class C { val count: int = 0\n func Test() { count = 1 } }", null)]
    [InlineData("abstract class C { abstract func Test() }", null)]
    [InlineData("abstract class Base { abstract func Test() -> unit }\nclass C : Base { override func Test() { 1 } }", null)]
    public void ReturnTypeSuggestions(string source, string? inferred) =>
        Check(new MissingReturnTypeAnnotationAnalyzer(), source, "RAV9001", inferred is null ? null : "Test",
            DiagnosticSeverity.Info, "Test", inferred);

    [Theory]
    [InlineData("func Test() { throw Exception(\"boom\") }", "throw Exception(\"boom\")")]
    [InlineData("func Test(name: string?) -> string {\n let value = name ?? {\n throw Exception(\"missing\")\n }\n value\n}", "throw Exception(\"missing\")")]
    [InlineData("func Test() -> int { return 42 }", null)]
    public void ExpectedFailure(string source, string? expected) =>
        Check(new ThrowStatementUseResultAnalyzer(), source, "RAV9013", expected);

    [Theory]
    [InlineData("x != null", true)]
    [InlineData("((null)) == x", true)]
    [InlineData("x == (null)", true)]
    [InlineData("x == 1", false)]
    [InlineData("x is null", false)]
    [InlineData("missing == null", false)]
    public void NullComparison(string comparison, bool reports) =>
        Check(new PreferIsNullOverEqualityAnalyzer(), "func Run(x: int?) { if " + comparison + " { } }",
            "RAV9015", reports ? comparison : null);

    [Theory]
    [InlineData("System.Action", "System.Action")]
    [InlineData("System.Action?", null)]
    [InlineData("Missing", null)]
    public void EventDelegate(string type, string? expected) =>
        Check(new EventDelegateMustBeNullableAnalyzer(), "class C {\n    event Clicked: " + type + ";\n}",
            "RAV9003", expected, DiagnosticSeverity.Warning, "Clicked", "() -> ()", "() -> ()?");

    [Fact]
    public void EventTypeExtensionsAreCallableFromCSharp()
    {
        var compilation = Compilation.Create("EventTypes", [],
            [MetadataReference.CreateFromFile(typeof(object).Assembly.Location)],
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var action = compilation.GetTypeByMetadataName("System.Action")!;
        Assert.True(action.ContainsDelegateType());
        Assert.False(action.IsEffectivelyNullable());
        Assert.False(compilation.GetSpecialType(SpecialType.System_Int32).ContainsDelegateType());
    }

    private static void Check(DiagnosticAnalyzer analyzer, string source, string id, string? expected,
        DiagnosticSeverity severity = DiagnosticSeverity.Warning, params object?[] arguments)
    {
        var tree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create("SyntaxAnalyzer", [tree],
            [MetadataReference.CreateFromFile(typeof(object).Assembly.Location)],
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var result = analyzer.AnalyzeWithResult(compilation, tree, default);
        Assert.True(result.Succeeded);
        if (expected is null)
        {
            Assert.Empty(result.Diagnostics);
            return;
        }

        var diagnostic = Assert.Single(result.Diagnostics);
        Assert.Equal(id, diagnostic.Id);
        Assert.Equal(arguments, diagnostic.GetMessageArgs());
        Assert.Equal(severity, diagnostic.Severity);
        Assert.True(diagnostic.Descriptor.IsEnabledByDefault);
        Assert.Same(tree, diagnostic.Location.SourceTree);
        var span = diagnostic.Location.SourceSpan;
        Assert.Equal(source.IndexOf(expected, StringComparison.Ordinal), span.Start);
        Assert.Equal(expected, source.Substring(span.Start, span.Length));
    }
}
