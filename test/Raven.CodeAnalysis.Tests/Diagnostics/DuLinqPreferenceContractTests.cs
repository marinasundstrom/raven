using Raven.CodeAnalysis.Diagnostics;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.Diagnostics;

[Trait("Target", "DotNet")]
public sealed class DuLinqPreferenceContractTests
{
    private static readonly MetadataReference[] References = TargetFrameworkResolver
        .GetReferenceAssemblies(TargetFrameworkResolver.ResolveVersion("net11.0"))
        .Select(MetadataReference.CreateFromFile).ToArray();

    [Theory]
    [InlineData("First()", "FirstOrError")]
    [InlineData("FirstOrDefault()", "FirstOrNone")]
    [InlineData("Single()", "SingleOrError")]
    [InlineData("SingleOrDefault()", "SingleOrNone")]
    [InlineData("Last()", "LastOrError")]
    [InlineData("LastOrDefault()", "LastOrNone")]
    [InlineData("ElementAt(0)", "ElementAtOrError")]
    [InlineData("ElementAtOrDefault(0)", "ElementAtOrNone")]
    [InlineData("Count()", null)]
    public void DotNetEnumerablePreference(string call, string? preferred)
    {
        const string prefix = "import System.Linq.*\nfunc Read(xs: int[]) -> int => xs.";
        var diagnostics = Analyze(prefix + call);
        if (preferred is null)
        {
            Assert.Empty(diagnostics);
            return;
        }

        var diagnostic = Assert.Single(diagnostics);
        Assert.Equal("RAV9014", diagnostic.Id);
        Assert.Equal(preferred, Assert.Single(diagnostic.GetMessageArgs()));
        Assert.Equal(prefix.Length, diagnostic.Location.SourceSpan.Start);
        Assert.Equal(call.IndexOf('('), diagnostic.Location.SourceSpan.Length);
    }

    [Theory]
    [InlineData("class Enumerable { func First() -> int => 1 }\nfunc Read(xs: Enumerable) -> int => xs.First()")]
    [InlineData("func First() -> int => 1\nfunc Read() -> int => First()")]
    [InlineData("func Read(xs: int[]) -> int => xs.Unknown()")]
    public void DotNetIgnoresUnrelatedOrUnresolvedCalls(string source) =>
        Assert.Empty(Analyze(source));

    private static IEnumerable<Diagnostic> Analyze(string source)
    {
        var tree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create("Preference", [tree], References,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var result = new PreferDuLinqExtensionsAnalyzer().AnalyzeWithResult(compilation, null, default);
        Assert.True(result.Succeeded);
        return result.Diagnostics;
    }
}
