using Raven.CodeAnalysis.Diagnostics;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.Diagnostics;

[Trait("Target", "Shared")]
public sealed class UnionCaseSuggestionContractTests
{
    private static readonly MetadataReference[] References = TargetFrameworkResolver
        .GetReferenceAssemblies(TargetFrameworkResolver.ResolveVersion("net11.0"))
        .Select(MetadataReference.CreateFromFile).ToArray();

    [Theory]
    [InlineData("Draw(Shape.Circle(2))", "Shape.Circle(2)", ".Circle(2)")]
    [InlineData("Draw(x: Shape.Circle(2))", "Shape.Circle(2)", ".Circle(2)")]
    [InlineData("let x: Shape = Shape.Circle(2)", "Shape.Circle(2)", ".Circle(2)")]
    [InlineData("let x: Shape = Shape.Empty", "Shape.Empty", ".Empty")]
    [InlineData("let x: Shape = Shape.Empty()", "Shape.Empty()", ".Empty()")]
    public void RewritesOnlyTheCaseExpression(string statement, string original, string rewritten)
    {
        var source = Source(statement);
        var diagnostic = Assert.Single(Analyze(source, true));
        Assert.Equal("RAV9011", diagnostic.Id);
        Assert.Equal("Shape", Assert.Single(diagnostic.GetMessageArgs()));
        Assert.Equal(source.IndexOf(original, StringComparison.Ordinal), diagnostic.Location.SourceSpan.Start);
        Assert.Equal(original.Length, diagnostic.Location.SourceSpan.Length);
        Assert.True(SuggestionsDiagnosticProperties.TryGetRewriteSuggestion(diagnostic, out var before, out var after));
        Assert.Equal(original, before);
        Assert.Equal(rewritten, after);
    }

    [Theory]
    [InlineData("Draw(Shape.Circle(2))", false)]
    [InlineData("let x: Shape = Shape.Circle(2)", false)]
    [InlineData("let x = Shape.Circle(2)", true)]
    [InlineData("let x: Shape = .Circle(2)", true)]
    [InlineData("Draw(.Circle(2))", true)]
    [InlineData("Draw(Shape.Create())", true)]
    [InlineData("let x: Shape = Shape.Create()", true)]
    [InlineData("let x: Shape = Shape.Missing(1)", true)]
    [InlineData("let x: Shape = Other.Circle(1)", true)]
    [InlineData("let x: int = 1", true)]
    public void SkipsInapplicableSuggestions(string statement, bool enabled) =>
        Assert.Empty(Analyze(Source(statement), enabled));

    private static string Source(string statement) => $$"""
        func Draw(x: Shape) {}
        func Run() {
            {{statement}}
        }
        union Shape {
            case Circle(radius: int)
            case Empty
            static func Create() -> Shape => .Circle(1)
        }
        union Other {
            case Circle(radius: int)
        }
        """;

    private static IEnumerable<Diagnostic> Analyze(string source, bool enabled)
    {
        var tree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create("Shapes", [tree], References,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary, enableSuggestions: enabled));
        DiagnosticAnalyzer[] analyzers = [new PreferTargetTypedUnionCaseAnalyzer(), new PreferTargetTypedUnionCaseInTargetTypedContextAnalyzer()];
        foreach (var analyzer in analyzers)
        {
            var result = analyzer.AnalyzeWithResult(compilation, tree, default);
            Assert.True(result.Succeeded);
            foreach (var diagnostic in result.Diagnostics)
                yield return diagnostic;
        }
    }
}
