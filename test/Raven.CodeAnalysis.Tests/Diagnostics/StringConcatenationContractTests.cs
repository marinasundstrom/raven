using Raven.CodeAnalysis.Diagnostics;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.Diagnostics;

[Trait("Target", "Shared")]
public sealed class StringConcatenationContractTests
{
    private static readonly MetadataReference[] References = TargetFrameworkResolver
        .GetReferenceAssemblies(TargetFrameworkResolver.ResolveVersion("net11.0"))
        .Select(MetadataReference.CreateFromFile).ToArray();

    [Theory]
    [InlineData("1 + 2")]
    [InlineData("name")]
    [InlineData("\"a\" + \"b\" + \"c\"", "+")]
    [InlineData("\"a\" + 1", "+")]
    [InlineData("\"a\" + true", "+")]
    [InlineData("\"a\" + (42)", "+")]
    [InlineData("\"a\" + 'x'", "+")]
    [InlineData("\"a\" + name", null, "\"a\" + name")]
    [InlineData("\"a\" + name + \"b\"", null, "\"a\" + name + \"b\"")]
    [InlineData("\"a\" + \"b\" + name", "+", "\"a\" + \"b\" + name")]
    [InlineData("name + (1 + 2)", null, "name + (1 + 2)")]
    [InlineData("var text = \"\"\n text += name")]
    [InlineData("var text = \"\"\n text += \"a\" + name", null, "\"a\" + name")]
    [InlineData("var text = \"\"\n let result = text += \"a\" + name", null, "\"a\" + name")]
    [InlineData("var text = \"\"\n text += \"a\" + \"b\"", "+")]
    public void ReportsMergeOperatorsAndOutermostInterpolation(string body, string? merge = null, string? interpolation = null)
    {
        var source = "func F(name: string) {\n " + body + "\n}";
        var tree = SyntaxTree.ParseText(source);
        var compilation = Compilation.Create("Concat", [tree], References, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var result = new StringConcatenationAnalyzer().AnalyzeWithResult(compilation, tree, default);
        Assert.True(result.Succeeded);
        var expected = new List<(string, int, int)>();
        if (merge is not null)
            expected.Add(("RAV9022", source.IndexOf(merge + " ", StringComparison.Ordinal), merge.Length));
        if (interpolation is not null)
            expected.Add(("RAV9021", source.IndexOf(interpolation, StringComparison.Ordinal), interpolation.Length));
        Assert.Equal(expected.Order(), result.Diagnostics.Select(d =>
            (d.Id, d.Location.SourceSpan.Start, d.Location.SourceSpan.Length)).Order());
    }
}
