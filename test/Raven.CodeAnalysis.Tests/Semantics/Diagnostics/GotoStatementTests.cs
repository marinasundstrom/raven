using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Testing;

using Xunit;

namespace Raven.CodeAnalysis.Semantics.Tests;

public class GotoStatementDiagnosticsTests : DiagnosticTestBase
{
    [Fact]
    public void DuplicateLabel_ReportsDiagnostic()
    {
        var code = """
func Main() {
label:
    goto label
label:
    return
}
""";

        var verifier = CreateVerifier(code,
            expectedDiagnostics: [
                new DiagnosticResult("RAV2500").WithSpan(2, 1, 2, 6).WithArguments("label"),
                new DiagnosticResult("RAV0162").WithSpan(4, 1, 5, 11)
            ]);

        verifier.Verify();
    }

    [Fact]
    public void GotoUndefinedLabel_ReportsDiagnostic()
    {
        var code = """
func Main() {
    goto missing
}
""";

        var verifier = CreateVerifier(code,
            expectedDiagnostics: [
                new DiagnosticResult("RAV2501").WithSpan(2, 10, 2, 17).WithArguments("missing")
            ]);

        verifier.Verify();
    }

    [Fact]
    public void LabelUsingReservedWord_ReportsDiagnostic()
    {
        var code = """
func Main() {
    int:
        return
}
""";

        var verifier = CreateVerifier(code,
            expectedDiagnostics: [
                new DiagnosticResult("RAV2502").WithSpan(2, 5, 2, 8).WithArguments("int")
            ]);

        verifier.Verify();
    }

    [Fact]
    public void GotoUsingReservedWord_ReportsDiagnostic()
    {
        var code = """
func Main() {
    goto int
}
""";

        var verifier = CreateVerifier(code,
            expectedDiagnostics: [
                new DiagnosticResult("RAV2502").WithSpan(2, 10, 2, 13).WithArguments("int")
            ]);

        verifier.Verify();
    }

    [Fact]
    public void GotoExitingUseScope_ReportsDiagnostic()
    {
        var code = """
import System.*

func Main() {
    if true {
        use resource = Disposable()
        goto exit
    }
exit:
    return
}

class Disposable : IDisposable {
    public init() {}
    public func Dispose() -> unit {}
}
""";

        var verifier = CreateVerifier(code,
            expectedDiagnostics: [
                new DiagnosticResult("RAV2503").WithSpan(6, 14, 6, 18)
            ]);

        verifier.Verify();
    }
}

public class GotoStatementSemanticTests : CompilationTestBase
{
    [Fact]
    public void GetDeclaredSymbol_ForLabel_ReturnsLabelSymbol()
    {
        var code = """
func Main() {
label:
    return
}
""";

        var (compilation, tree) = CreateCompilation(code);
        var model = compilation.GetSemanticModel(tree);
        var labeled = tree.GetRoot().DescendantNodes().OfType<LabeledStatementSyntax>().Single();

        var symbol = Assert.IsAssignableFrom<LabelSymbol>(model.GetDeclaredSymbol(labeled));
        Assert.Equal("label", symbol.Name);
    }

    [Fact]
    public void GetSymbolInfo_ForGoto_ReturnsLabelSymbol()
    {
        var code = """
func Main() {
label:
    goto label
    return
}
""";

        var (compilation, tree) = CreateCompilation(code);
        var model = compilation.GetSemanticModel(tree);
        var gotoStatement = tree.GetRoot().DescendantNodes().OfType<GotoStatementSyntax>().Single();

        var info = model.GetSymbolInfo(gotoStatement);
        var symbol = Assert.IsAssignableFrom<LabelSymbol>(info.Symbol);
        Assert.Equal("label", symbol.Name);
    }

    [Fact]
    public void GetSymbolInfo_ForGotoWithEscapedIdentifier_ReturnsLabelSymbol()
    {
        var code = """
func Main() {
@loop:
    goto @loop
    return
}
""";

        var (compilation, tree) = CreateCompilation(code);
        var model = compilation.GetSemanticModel(tree);
        var labeled = tree.GetRoot().DescendantNodes().OfType<LabeledStatementSyntax>().Single();
        var gotoStatement = tree.GetRoot().DescendantNodes().OfType<GotoStatementSyntax>().Single();

        var declared = Assert.IsAssignableFrom<LabelSymbol>(model.GetDeclaredSymbol(labeled));
        Assert.Equal("loop", declared.Name);

        var info = model.GetSymbolInfo(gotoStatement);
        var symbol = Assert.IsAssignableFrom<LabelSymbol>(info.Symbol);
        Assert.Equal("loop", symbol.Name);
    }

    [Fact]
    public void AnalyzeControlFlow_GotoEnteringRegion_ReportsEntry()
    {
        var code = """
func Main() {
    goto target
target:
    return
}
""";

        var (compilation, tree) = CreateCompilation(code);
        var model = compilation.GetSemanticModel(tree);
        var labeled = tree.GetRoot().DescendantNodes().OfType<LabeledStatementSyntax>().Single();

        var analysis = model.AnalyzeControlFlow(labeled);

        var entry = Assert.Single(analysis.EntryPoints);
        Assert.Same(labeled, entry);
    }

    [Fact]
    public void HasExternalGotoToLabel_GotoOutsideRegion_ReturnsTrue()
    {
        var code = """
func Main() {
    goto target
target:
    return
}
""";

        var (compilation, tree) = CreateCompilation(code);
        var model = compilation.GetSemanticModel(tree);
        var labeled = tree.GetRoot().DescendantNodes().OfType<LabeledStatementSyntax>().Single();

        var region = new ControlFlowRegion(labeled);

        Assert.True(model.HasExternalGotoToLabel(labeled, region));
    }

    [Fact]
    public void LocalFunctionCannotJumpToEnclosingLabel()
    {
        var (compilation, tree) = CreateCompilation("""
            func Main() {
                outer: loop {
                    func Inner() {
                        goto outer
                    }
                    Inner()
                    break
                }
            }
            """);
        var model = compilation.GetSemanticModel(tree);
        var jump = tree.GetRoot().DescendantNodes().OfType<GotoStatementSyntax>().Single();
        Assert.Contains(compilation.GetDiagnostics(), d => d.Id == "RAV2501");
        Assert.Null(model.GetLabelTarget(jump));
        var binder = model.GetBinder(jump);
        Assert.Empty(binder.LookupSymbols("outer").OfType<LabelSymbol>());
        Assert.DoesNotContain(binder.LookupAvailableSymbols().OfType<LabelSymbol>(), label => label.Name == "outer");
    }

    [Fact]
    public void SameLabelNameInNestedFunctionResolvesToItsOwnDeclaration()
    {
        var (compilation, tree) = CreateCompilation("""
            func Main() {
                outer: loop {
                    func Inner() {
                        goto outer
                        outer: return
                    }
                    Inner()
                    break
                }
            }
            """);
        var model = compilation.GetSemanticModel(tree);
        var root = tree.GetRoot();
        var jump = root.DescendantNodes().OfType<GotoStatementSyntax>().Single();
        Assert.DoesNotContain(compilation.GetDiagnostics(), d => d.Id is "RAV2500" or "RAV2501");
        Assert.Equal(root.DescendantNodes().OfType<LabeledStatementSyntax>().Last().Span, model.GetLabelTarget(jump)?.Span);
    }
}
