using Raven.CodeAnalysis.Diagnostics;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Testing;

namespace Raven.CodeAnalysis.Tests.Diagnostics;

public sealed class UnusedImportDirectiveAnalyzerTests : AnalyzerTestBase
{
    [Fact, Trait("Target", "Shared")]
    public void RepeatedLocalTypeReferences_DoNotConsumeSameNamedImport()
    {
        const string code = """
import System.Text.*
import System.*

class Consumer {
    func First(value: StringBuilder) -> StringBuilder => value
    func Second(value: StringBuilder) -> StringBuilder => value
    func Third(value: String) -> String => value
}

class StringBuilder {}

func Main() {}
""";

        CreateAnalyzerVerifier<UnusedImportDirectiveAnalyzer>(
            code,
            [
                new DiagnosticResult(UnusedImportDirectiveAnalyzer.DiagnosticId)
                    .WithLocation(1, 8)
                    .WithArguments("System.Text")
            ]).Verify();
    }

    [Fact]
    public void ReportsCompilationUnitNamespaceImport_WhenNoMemberFromImportedNamespaceIsUsed()
    {
        const string code = """
import System.Text.*
import System.*

let text: String = "ok"
""";

        var verifier = CreateAnalyzerVerifier<UnusedImportDirectiveAnalyzer>(
            code,
            [
                new DiagnosticResult(UnusedImportDirectiveAnalyzer.DiagnosticId)
                    .WithLocation(1, 8)
                    .WithArguments("System.Text")
            ]);

        verifier.Verify();
    }

    [Fact]
    public void DoesNotReportCompilationUnitNamespaceImport_WhenTypeFromImportedNamespaceIsUsed()
    {
        const string code = """
import System.*

let text: String = "ok"
""";

        var verifier = CreateAnalyzerVerifier<UnusedImportDirectiveAnalyzer>(code);

        verifier.Verify();
    }

    [Fact]
    public void DoesNotReportCompilationUnitNamespaceImport_WhenNestedNamespaceIsUsedByQualifiedName()
    {
        const string code = """
import System.*

let options: Text.Json.JsonSerializerOptions = Text.Json.JsonSerializerOptions()
""";

        var verifier = CreateAnalyzerVerifier<UnusedImportDirectiveAnalyzer>(code);

        verifier.Verify();
    }

    [Fact]
    public void DoesNotReportNamespaceImport_WhenImportedTypeIsUsedUnqualified()
    {
        const string code = """
import System.Text.Json.*

let options = JsonSerializerOptions()
let json = JsonSerializer.Serialize(options)
""";

        var verifier = CreateAnalyzerVerifier<UnusedImportDirectiveAnalyzer>(code);

        verifier.Verify();
    }

    [Fact]
    public void DoesNotReportSourceNamespaceImport_WhenNamespaceFunctionOrConstIsUsed()
    {
        var membersTree = SyntaxTree.ParseText("""
namespace Utilities

public func Test() -> unit {
}

public const DefaultCount: int = 3
""");
        var mainTree = SyntaxTree.ParseText("""
import Utilities.*

func Main() -> unit {
    Test()
    let count = DefaultCount
}
""");
        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.ConsoleApplication))
            .AddSyntaxTrees(membersTree, mainTree)
            .AddReferences(TestMetadataReferences.Default);

        var diagnostics = new UnusedImportDirectiveAnalyzer()
            .Analyze(compilation, mainTree)
            .Where(static diagnostic => diagnostic.Id == UnusedImportDirectiveAnalyzer.DiagnosticId)
            .ToArray();

        Assert.Empty(diagnostics);
    }

    [Fact]
    public void ReportsNamespaceScopedImport_WhenNoMemberFromImportedNamespaceIsUsedInNamespace()
    {
        const string code = """
namespace Sample {
    import System.Text.*
    import System.*

    func Main() {
        let text: String = "ok"
    }
}
""";

        var verifier = CreateAnalyzerVerifier<UnusedImportDirectiveAnalyzer>(
            code,
            [
                new DiagnosticResult(UnusedImportDirectiveAnalyzer.DiagnosticId)
                    .WithLocation(2, 12)
                    .WithArguments("System.Text")
            ]);

        verifier.Verify();
    }

    [Fact]
    public void DoesNotReportOuterNamespaceImport_WhenUsedInsideNestedNamespace()
    {
        const string code = """
namespace Outer {
    import System.*

    namespace Inner {
        func Main() {
            let text: String = "ok"
        }
    }
}
""";

        var verifier = CreateAnalyzerVerifier<UnusedImportDirectiveAnalyzer>(code);

        verifier.Verify();
    }

    [Fact]
    public void ReportsImport_WhenOnlyFullyQualifiedNameUsesThatNamespace()
    {
        const string code = """
import System.*

let text: System.String = "ok"
""";

        var verifier = CreateAnalyzerVerifier<UnusedImportDirectiveAnalyzer>(
            code,
            [
                new DiagnosticResult(UnusedImportDirectiveAnalyzer.DiagnosticId)
                    .WithLocation(1, 8)
                    .WithArguments("System")
            ]);

        verifier.Verify();
    }
}
