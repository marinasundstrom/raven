using Raven.CodeAnalysis;
using Raven.CodeAnalysis.Syntax;

using Xunit;

namespace Raven.CodeAnalysis.Semantics.Tests;

public class PartialMemberModifierTests : CompilationTestBase
{
    [Theory, Trait("Target", "Shared")]
    [InlineData("class", "partial func Run() -> unit;", "RAV0604")]
    [InlineData("class", "partial func Run() -> unit { }", "RAV0605")]
    [InlineData("class", "partial val Name: string { get; }", "RAV0607")]
    [InlineData("class", "partial val Name: string { get => \"a\" }", "RAV0609")]
    [InlineData("class", "partial event Changed: System.Action;", "RAV0614")]
    [InlineData("class", "partial event Changed: System.Action { add { } remove { } }", "RAV0615")]
    [InlineData("interface", "partial func Run() -> unit;", "RAV0604")]
    public void NestedPartialMemberReportsMissingPart(string container, string member, string expected)
    {
        var tree = SyntaxTree.ParseText($$"""
            {{container}} Outer {
                partial class Inner {
                    {{member}}
                }
            }
            """);
        var compilation = CreateCompilation(tree, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var diagnostic = Assert.Single(compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error));
        Assert.Equal(expected, diagnostic.Id);
        Assert.Same(tree, diagnostic.Location.SourceTree);
        Assert.Equal(2, diagnostic.Location.GetLineSpan().StartLinePosition.Line);
    }

    [Theory, Trait("Target", "Shared")]
    [InlineData(false, false)]
    [InlineData(false, true)]
    [InlineData(true, false)]
    [InlineData(true, true)]
    public void CompletePartialMembersAcrossFilesHaveNoMissingPart(bool nested, bool reverse)
    {
        SyntaxTree Part(string members, string path)
        {
            var source = $"partial class Inner {{ {members} }}";
            return SyntaxTree.ParseText(nested ? $"partial class Outer {{ {source} }}" : source, path: path);
        }

        var definition = Part("""
            partial func Run() -> unit;
            partial val Name: string { get; }
            partial event Changed: System.Action;
            """, "Definition.rvn");
        var implementation = Part("""
            partial func Run() -> unit { }
            partial val Name: string { get => "a" }
            partial event Changed: System.Action { add { } remove { } }
            """, "Implementation.rvn");
        var trees = reverse ? new[] { implementation, definition } : [definition, implementation];
        var compilation = CreateCompilation(trees, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        Assert.Empty(compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error));
    }

    [Fact]
    public void PartialModifier_OnConstructor_ReportsDiagnostic()
    {
        const string source = """
class C {
    partial init() { }
}
""";

        var tree = SyntaxTree.ParseText(source);
        var compilation = CreateCompilation(tree, new CompilationOptions(OutputKind.DynamicallyLinkedLibrary), assemblyName: "lib");
        var diagnostics = compilation.GetDiagnostics();
        var diagnostic = Assert.Single(diagnostics.Where(d => d.Descriptor.Id == "RAV0332"));
        Assert.Contains("partial", diagnostic.ToString());
    }
}
