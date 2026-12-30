using Raven.CodeAnalysis.Diagnostics;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.Diagnostics;

public sealed class UnusedImportContractTests
{
    private static readonly MetadataReference[] References = TargetFrameworkResolver
        .GetReferenceAssemblies(TargetFrameworkResolver.ResolveVersion("net11.0"))
        .Select(MetadataReference.CreateFromFile).ToArray();

    [Theory]
    [Trait("Target", "DotNet")]
    [InlineData("import System.Text.*\nimport System.*\nlet text: String = \"ok\"", "System.Text")]
    [InlineData("import System.*\nlet text: System.String = \"ok\"", "System")]
    [InlineData("import System.*\nlet options: Text.Json.JsonSerializerOptions = Text.Json.JsonSerializerOptions()", null)]
    [InlineData("import System.Text.*\nlet text = StringBuilder()", null)]
    [InlineData("import System.Text.StringBuilder\nlet x = 1", null)]
    [InlineData("import System.Linq.*\nfunc CountAll(xs: int[]) -> int => xs.Count()", null)]
    [InlineData("import System.Linq.*\nfunc CountAll(xs: int[]) -> int => xs.Length", "System.Linq")]
    [InlineData("import System.Linq.*\nfunc CountAll(xs: int[]) -> int => System.Linq.Enumerable.Count(xs)", "System.Linq")]
    [InlineData("namespace Outer {\n import System.*\n namespace Inner { func F(x: String) {} }\n}", null)]
    [InlineData("namespace A {\n import System.*\n}\nnamespace B {\n import System.*\n func Run(x: String) {}\n}", "System")]
    [InlineData("import System.*\nnamespace System.Text { class C {} }", "System")]
    [InlineData("import System.Text.*\nlet x =\n", null)]
    public void DotNetWildcardImports(string source, string? unused) => Check(source, unused);

    [Theory]
    [Trait("Target", "Shared")]
    [InlineData("import Utility.*\nfunc Main() { Work() }", null)]
    [InlineData("import Utility.*\nfunc Main() { let x = 1.Go() }", null)]
    [InlineData("import Utility.*\nfunc Main() { let x = 1 }", "Utility")]
    [InlineData("import Utility.*\nfunc Main() { Utility.Work() }", "Utility")]
    [InlineData("import Missing.*\nfunc Main() {}", null)]
    public void SourceNamespaceInAnotherTree(string source, string? unused)
    {
        var declarations = SyntaxTree.ParseText("""
            namespace Utility
            public func Work() -> unit {}
            public extension Extras for int {
                func Go() -> int => 1
            }
            """, path: "Utility.rvn");
        Check(source, unused, declarations);
    }

    [Theory]
    [Trait("Target", "Shared")]
    [InlineData("func Main() { Work() }", null)]
    [InlineData("func Main() {}", "Utility.Tools")]
    public void NestedSourceNamespace(string body, string? unused)
    {
        var declarations = SyntaxTree.ParseText("namespace Utility.Tools\npublic func Work() -> unit {}", path: "Tools.rvn");
        Check("import Utility.Tools.*\n" + body, unused, declarations);
    }

    private static void Check(string source, string? unused, SyntaxTree? declarations = null)
    {
        var tree = SyntaxTree.ParseText(source, path: "Main.rvn");
        var compilation = Compilation.Create("Imports", declarations is null ? [tree] : [declarations, tree],
            References, new CompilationOptions(OutputKind.ConsoleApplication));
        var analyzer = new UnusedImportDirectiveAnalyzer();
        var result = analyzer.AnalyzeWithResult(compilation, tree, default);
        Assert.True(result.Succeeded);
        Assert.True(analyzer.ConcurrentExecutionEnabled);
        if (source.Contains("xs.Count()", StringComparison.Ordinal) || source.Contains("1.Go()", StringComparison.Ordinal))
        {
            var call = Assert.Single(tree.GetRoot().DescendantNodes().OfType<InvocationExpressionSyntax>());
            var method = Assert.IsAssignableFrom<MethodSymbol>(compilation.GetSemanticModel(tree).GetSymbolInfo(call).Symbol);
            Assert.True(method.IsExtensionMethod);
        }

        if (unused is null)
        {
            Assert.Empty(result.Diagnostics);
            return;
        }

        var diagnostic = Assert.Single(result.Diagnostics);
        Assert.Equal("RAV9031", diagnostic.Id);
        Assert.Equal(DiagnosticSeverity.Hidden, diagnostic.Severity);
        Assert.Equal(unused, Assert.Single(diagnostic.GetMessageArgs()));
        Assert.Same(tree, diagnostic.Location.SourceTree);
        Assert.Equal(source.IndexOf(unused + ".*", StringComparison.Ordinal), diagnostic.Location.SourceSpan.Start);
        Assert.Equal(unused.Length + 2, diagnostic.Location.SourceSpan.Length);
    }
}
