using Raven.CodeAnalysis.Diagnostics;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.Diagnostics;

[Trait("Target", "Shared")]
public sealed class DisposableObjectContractTests
{
    [Theory]
    [InlineData("unit", "let resource = Make()", "resource")]
    [InlineData("unit", "let resource = Resource()", "resource")]
    [InlineData("unit", "use resource = Make()", null)]
    [InlineData("unit", "let resource = Make()\n resource.Dispose()", null)]
    [InlineData("unit", "Make()", "Make()")]
    [InlineData("unit", "Resource()", "Resource()")]
    [InlineData("unit", "Make().Dispose()", null)]
    [InlineData("unit", "_ = Make()", "Make()")]
    [InlineData("Resource", "Make()", null)]
    [InlineData("Resource", "let resource = Make()\n return resource", null)]
    [InlineData("Resource", "let resource = Make()\n resource", null)]
    [InlineData("Resource", "let resource = Make()\n (resource)", null)]
    [InlineData("Resource", "let resource = Make()\n Make()", "resource")]
    [InlineData("unit", "let resource = Make()\n resource", "resource")]
    [InlineData("unit", "var resource = Make()\n resource = Make()\n resource.Dispose()", "resource")]
    [InlineData("unit", "let resource = Make()\n return", "resource")]
    public void TracksDisposableOwnership(string returnType, string body, string? expected)
    {
        var source = $$"""
            import System.*
            class Resource : IDisposable {
                public init() {}
                public func Dispose() -> unit {}
            }
            func Make() -> Resource { Resource() }
            func Run() -> {{returnType}} {
                {{body}}
            }
            """;
        var tree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create("Resources", [tree],
            [MetadataReference.CreateFromFile(typeof(object).Assembly.Location)],
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var analyzer = new DisposableObjectAnalyzer();
        var result = analyzer.AnalyzeWithResult(compilation, tree, default);
        Assert.True(result.Succeeded);
        if (expected is null)
        {
            Assert.Empty(result.Diagnostics);
            return;
        }

        var diagnostic = Assert.Single(result.Diagnostics);
        Assert.Equal("RAV9033", diagnostic.Id);
        Assert.Same(tree, diagnostic.Location.SourceTree);
        var start = source.LastIndexOf(body, StringComparison.Ordinal) + body.IndexOf(expected, StringComparison.Ordinal);
        Assert.Equal(start, diagnostic.Location.SourceSpan.Start);
        Assert.Equal(expected.Length, diagnostic.Location.SourceSpan.Length);
    }
}
