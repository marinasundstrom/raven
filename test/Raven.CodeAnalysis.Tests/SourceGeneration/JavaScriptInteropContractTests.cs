using System.Linq;

using Raven.CodeAnalysis.Syntax;

using Xunit;

namespace Raven.CodeAnalysis.Tests.SourceGeneration;

[Trait("Target", "DotNet")]
public sealed class JavaScriptInteropContractTests
{
    [Fact]
    public void QualifiedAttributesGenerateNamespacedImportsAndExportsInDeclarationOrder()
    {
        var compilation = CreateCompilation("""
            namespace Browser {
                partial class Interop {
                    [System.Runtime.InteropServices.JavaScript.JSImportAttribute("write", "app")]
                    static partial func Write(message: string);

                    static func Unrelated() -> string => "ignored"

                    [System.Runtime.InteropServices.JavaScript.JSExport]
                    static func Zero() -> string => ""

                    [System.Runtime.InteropServices.JavaScript.JSExportAttribute]
                    static func Join(a: string, b: string) -> string => a + b
                }
            }
            """);

        Assert.True(JavaScriptInteropGenerator.HasCandidate(compilation));
        var driver = GeneratorDriver.Create(new JavaScriptInteropGenerator())
            .RunGeneratorsAndUpdateCompilation(compilation, out var output, out var diagnostics);

        Assert.Empty(diagnostics);
        var sources = driver.GetRunResult().GeneratedSources;
        Assert.Equal(2, sources.Length);
        var import = sources.Single(source => source.HintName.Contains("Interop_Write_")).SourceText.ToString();
        Assert.Contains("namespace Browser {", import);
        Assert.Contains("static partial func Write(message: string)", import);
        var exports = sources.Single(source => source.HintName.EndsWith("/JSExports.g.rvn")).SourceText.ToString();
        Assert.Contains("Browser.Interop:Zero", exports);
        Assert.Contains("__Wrapper_Zero_1310674786", exports);
        Assert.Contains("__Wrapper_Join_271973316", exports);
        Assert.True(exports.IndexOf("Browser.Interop:Zero", System.StringComparison.Ordinal) <
                    exports.IndexOf("Browser.Interop:Join", System.StringComparison.Ordinal));
        Assert.DoesNotContain("Unrelated", exports);
        Assert.Empty(output.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error));
    }

    [Fact]
    public void MatchingShortNameRequiresTheJavaScriptAttributeIdentity()
    {
        var compilation = CreateCompilation("""
            import System.*

            class JSExportAttribute : Attribute {}

            partial class Local {
                [JSExport]
                static func Value() -> string => "local"
            }
            """);

        Assert.True(JavaScriptInteropGenerator.HasCandidate(compilation));
        var driver = GeneratorDriver.Create(new JavaScriptInteropGenerator())
            .RunGeneratorsAndUpdateCompilation(compilation, out _, out var diagnostics);
        Assert.Empty(diagnostics);
        Assert.Empty(driver.GetRunResult().GeneratedSources);
        Assert.Empty(compilation.GetDiagnostics().Where(d => d.Severity == DiagnosticSeverity.Error));
    }

    private static Compilation CreateCompilation(string source)
        => Compilation.Create(
            "interop-contract",
            [SyntaxTree.ParseText(source)],
            TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary).WithAllowUnsafe(true));
}
