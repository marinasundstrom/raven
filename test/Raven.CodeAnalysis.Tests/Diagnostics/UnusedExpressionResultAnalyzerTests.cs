using Raven.CodeAnalysis.Diagnostics;
using Raven.CodeAnalysis.Testing;

namespace Raven.CodeAnalysis.Tests.Diagnostics;

public sealed class UnusedExpressionResultAnalyzerTests : AnalyzerTestBase
{
    [Fact]
    public void NestedConditionalBuilderResult_IsConsumedByArrowBody()
    {
        const string code = """
            import System.Collections.Immutable.*
            func Pick(first: ImmutableArray<int>?, second: ImmutableArray<int>, indexer: bool) -> ImmutableArray<int>
                => if !indexer { [] } else { first ??
                    (if !second.IsEmpty { second.RemoveAt(0) } else { [] }) }
            """;
        CreateAnalyzerVerifier<UnusedExpressionResultAnalyzer>(code,
            disabledDiagnostics: [CompilerDiagnostics.ConsoleApplicationRequiresEntryPoint.Id]).Verify();
    }

    [Fact]
    public void DefaultModeChecksDiscardedCarriersAfterPropagation()
    {
        const string code = """
import System.*
func Write(value: Result<unit, string>) -> Result<unit, string> => value
func Read(value: Optional<int>) -> Optional<int> => value
func Nested(value: Result<Optional<int>, string>) -> Result<Optional<int>, string> => value
func Test(value: Result<unit, string>, page: Optional<int>, nested: Result<Optional<int>, string>) -> Result<unit, string> {
    Write(value)
    Read(page)
    Write(value)?
    Nested(nested)?
    ReadNumber()?
    Write(value)!
    ReadNumber()!
    Nested(nested)!
    _ = Read(page)
    return Write(value)
}
func ReadNumber() -> Result<int, string> => .Ok(42)
""";
        CreateAnalyzerVerifier<UnusedExpressionResultAnalyzer>(
            code,
            expectedDiagnostics:
            [
                new DiagnosticResult(UnusedExpressionResultAnalyzer.DiagnosticId).WithSpan(6, 5, 6, 17),
                new DiagnosticResult(UnusedExpressionResultAnalyzer.DiagnosticId).WithSpan(7, 5, 7, 15),
                new DiagnosticResult(UnusedExpressionResultAnalyzer.DiagnosticId).WithSpan(9, 5, 9, 20),
                new DiagnosticResult(UnusedExpressionResultAnalyzer.DiagnosticId).WithSpan(13, 5, 13, 20)
            ],
            disabledDiagnostics: [CompilerDiagnostics.ConsoleApplicationRequiresEntryPoint.Id],
            additionalReferences: [TestMetadataReferences.RavenCore]).Verify();
    }

    [Theory]
    [InlineData("Console", "Console")]
    [InlineData("System.Console", "Console")]
    [InlineData("System.Collections.Generic.List<int>", "List<int>")]
    public void TypeExpressionStatement_ReportsOnlyCompilerError(string expression, string typeName)
    {
        var code = $$"""
import System.*
func Main() -> () {
    {{expression}}
}
""";

        var verifier = CreateAnalyzerVerifier<UnusedExpressionResultAnalyzer>(
            code,
            expectedDiagnostics:
            [
                new DiagnosticResult(CompilerDiagnostics.TypeUsedAsValue.Id)
                    .WithArguments(typeName)
                    .WithSpan(3, 5, 3, 5 + expression.Length)
            ]);
        verifier.Verify();
    }

    [Fact]
    public void TypeExpressionStatement_BeforeAnotherStatement_ReportsOnlyCompilerError()
    {
        const string code = """
import System.*
func Main() -> () {
    Console
    Console.WriteLine("hello")
}
""";

        CreateAnalyzerVerifier<UnusedExpressionResultAnalyzer>(
            code,
            expectedDiagnostics:
            [
                new DiagnosticResult(CompilerDiagnostics.TypeUsedAsValue.Id)
                    .WithArguments("Console")
                    .WithSpan(3, 5, 3, 12)
            ]).Verify();
    }

    [Fact]
    public void LocalNamedConsole_StillReportsUnusedValue()
    {
        const string code = """
func Main() -> () {
    let Console = 42
    Console
}
""";

        CreateAnalyzerVerifier<UnusedExpressionResultAnalyzer>(
            code,
            expectedDiagnostics:
            [
                new DiagnosticResult(UnusedExpressionResultAnalyzer.DiagnosticId)
                    .WithSpan(3, 5, 3, 12)
            ]).Verify();
    }

    [Fact]
    public void UserDefinedTypeExpressionStatement_ReportsOnlyCompilerError()
    {
        const string code = """
class Widget {}
func Main() -> () {
    Widget
}
""";

        CreateAnalyzerVerifier<UnusedExpressionResultAnalyzer>(
            code,
            expectedDiagnostics:
            [
                new DiagnosticResult(CompilerDiagnostics.TypeUsedAsValue.Id)
                    .WithArguments("Widget")
                    .WithSpan(3, 5, 3, 11)
            ]).Verify();
    }

    [Fact]
    public void BinaryExpressionStatement_InImplicitUnitFunction_ReportsDiagnostic()
    {
        const string code = """
func A(x: int) {
    42 + x
}
""";

        var verifier = CreateAnalyzerVerifier<UnusedExpressionResultAnalyzer>(
            code,
            expectedDiagnostics:
            [
                new DiagnosticResult(UnusedExpressionResultAnalyzer.DiagnosticId)
                    .WithSpan(2, 5, 2, 11)
            ],
            disabledDiagnostics: [CompilerDiagnostics.ConsoleApplicationRequiresEntryPoint.Id]);

        verifier.Verify();
    }

    [Fact]
    public void BinaryExpressionStatement_InExplicitUnitFunction_ReportsDiagnostic()
    {
        const string code = """
func A(x: int) -> () {
    42 + x
}
""";

        var verifier = CreateAnalyzerVerifier<UnusedExpressionResultAnalyzer>(
            code,
            expectedDiagnostics:
            [
                new DiagnosticResult(UnusedExpressionResultAnalyzer.DiagnosticId)
                    .WithSpan(2, 5, 2, 11)
            ],
            disabledDiagnostics: [CompilerDiagnostics.ConsoleApplicationRequiresEntryPoint.Id]);

        verifier.Verify();
    }

    [Fact]
    public void UnaryExpressionStatement_ReportsDiagnostic()
    {
        const string code = """
func A(x: int) -> () {
    -x
}
""";

        var verifier = CreateAnalyzerVerifier<UnusedExpressionResultAnalyzer>(
            code,
            expectedDiagnostics:
            [
                new DiagnosticResult(UnusedExpressionResultAnalyzer.DiagnosticId)
                    .WithSpan(2, 5, 2, 7)
            ],
            disabledDiagnostics: [CompilerDiagnostics.ConsoleApplicationRequiresEntryPoint.Id]);

        verifier.Verify();
    }

    [Fact]
    public void LocalReferenceExpressionStatement_ReportsDiagnostic()
    {
        const string code = """
func A(x: int) -> () {
    x
}
""";

        var verifier = CreateAnalyzerVerifier<UnusedExpressionResultAnalyzer>(
            code,
            expectedDiagnostics:
            [
                new DiagnosticResult(UnusedExpressionResultAnalyzer.DiagnosticId)
                    .WithSpan(2, 5, 2, 6)
            ],
            disabledDiagnostics: [CompilerDiagnostics.ConsoleApplicationRequiresEntryPoint.Id]);

        verifier.Verify();
    }

    [Fact]
    public void LiteralExpressionStatement_ReportsDiagnostic()
    {
        const string code = """
func A() -> () {
    42
}
""";

        var verifier = CreateAnalyzerVerifier<UnusedExpressionResultAnalyzer>(
            code,
            expectedDiagnostics:
            [
                new DiagnosticResult(UnusedExpressionResultAnalyzer.DiagnosticId)
                    .WithSpan(2, 5, 2, 7)
            ],
            disabledDiagnostics: [CompilerDiagnostics.ConsoleApplicationRequiresEntryPoint.Id]);

        verifier.Verify();
    }

    [Fact]
    public void UnitExpressionStatement_DoesNotReport()
    {
        const string code = """
func A() -> () {
    ()
}
""";

        var verifier = CreateAnalyzerVerifier<UnusedExpressionResultAnalyzer>(
            code,
            expectedDiagnostics: [],
            disabledDiagnostics: [CompilerDiagnostics.ConsoleApplicationRequiresEntryPoint.Id]);

        verifier.Verify();
    }

    [Fact]
    public void InvocationExpressionStatement_AsUnitCallableTail_ReportsDiagnostic()
    {
        const string code = """
func Compute() -> int {
    42
}

func A() -> () {
    Compute()
}
""";

        var verifier = CreateAnalyzerVerifier<UnusedExpressionResultAnalyzer>(
            code,
            expectedDiagnostics:
            [
                new DiagnosticResult(UnusedExpressionResultAnalyzer.DiagnosticId)
                    .WithSpan(6, 5, 6, 14)
            ],
            disabledDiagnostics: [CompilerDiagnostics.ConsoleApplicationRequiresEntryPoint.Id]);

        verifier.Verify();
    }

    [Fact]
    public void InvocationExpressionStatement_AsImplicitUnitCallableTail_ReportsDiagnostic()
    {
        const string code = """
func Compute() -> int {
    42
}

func A() {
    Compute()
}
""";

        var verifier = CreateAnalyzerVerifier<UnusedExpressionResultAnalyzer>(
            code,
            expectedDiagnostics:
            [
                new DiagnosticResult(UnusedExpressionResultAnalyzer.DiagnosticId)
                    .WithSpan(6, 5, 6, 14)
            ],
            disabledDiagnostics: [CompilerDiagnostics.ConsoleApplicationRequiresEntryPoint.Id]);

        verifier.Verify();
    }

    [Fact]
    public void InvocationExpressionStatement_BeforeUnitCallableTail_DoesNotReport()
    {
        const string code = """
func Compute() -> int {
    42
}

func Log() -> () { }

func A() -> () {
    Compute()
    Log()
}
""";

        var verifier = CreateAnalyzerVerifier<UnusedExpressionResultAnalyzer>(
            code,
            expectedDiagnostics: [],
            disabledDiagnostics: [CompilerDiagnostics.ConsoleApplicationRequiresEntryPoint.Id]);

        verifier.Verify();
    }

    [Fact]
    public void BinaryExpressionContainingInvocation_BeforeUnitCallableTail_ReportsDiagnostic()
    {
        const string code = """
func Compute() -> int {
    40
}

func Log() -> () { }

func A() -> () {
    2 + Compute()
    Log()
}
""";

        var verifier = CreateAnalyzerVerifier<UnusedExpressionResultAnalyzer>(
            code,
            expectedDiagnostics:
            [
                new DiagnosticResult(UnusedExpressionResultAnalyzer.DiagnosticId)
                    .WithSpan(8, 5, 8, 18)
            ],
            disabledDiagnostics: [CompilerDiagnostics.ConsoleApplicationRequiresEntryPoint.Id]);

        verifier.Verify();
    }

    [Fact]
    public void InvocationExpressionStatement_InFullMode_ReportsSingleUnusedResultDiagnostic()
    {
        const string code = """
func Compute() -> int {
    42
}

func Log() -> () { }

func A() -> () {
    Compute()
    Log()
}
""";

        var verifier = CreateAnalyzerVerifier<UnusedExpressionResultAnalyzer>(
            code,
            expectedDiagnostics:
            [
                new DiagnosticResult(UnusedExpressionResultAnalyzer.DiagnosticId)
                    .WithSpan(8, 5, 8, 14)
            ],
            disabledDiagnostics: [CompilerDiagnostics.ConsoleApplicationRequiresEntryPoint.Id],
            returnedValueHandlingMode: ReturnedValueHandlingMode.Full);

        verifier.Verify();
    }

    [Fact]
    public void InvocationAssignedToDiscard_AsUnitCallableTail_DoesNotReport()
    {
        const string code = """
func Compute() -> int {
    42
}

func A() -> () {
    _ = Compute()
}
""";

        var verifier = CreateAnalyzerVerifier<UnusedExpressionResultAnalyzer>(
            code,
            expectedDiagnostics: [],
            disabledDiagnostics: [CompilerDiagnostics.ConsoleApplicationRequiresEntryPoint.Id]);

        verifier.Verify();
    }

    [Fact]
    public void InvocationExpressionStatement_AsActionLambdaTail_ReportsDiagnostic()
    {
        const string code = """
import System.*

func Compute() -> int {
    42
}

let action: Action = func () {
    Compute()
}
""";

        var verifier = CreateAnalyzerVerifier<UnusedExpressionResultAnalyzer>(
            code,
            expectedDiagnostics:
            [
                new DiagnosticResult(UnusedExpressionResultAnalyzer.DiagnosticId)
                    .WithSpan(8, 5, 8, 14)
            ],
            disabledDiagnostics: [CompilerDiagnostics.ConsoleApplicationRequiresEntryPoint.Id]);

        verifier.Verify();
    }

    [Fact]
    public void InvocationExpressionStatement_AsInferredValueLambdaTail_DoesNotReport()
    {
        const string code = """
func Compute() -> int {
    42
}

let calculate = func () {
    Compute()
}
""";

        var verifier = CreateAnalyzerVerifier<UnusedExpressionResultAnalyzer>(
            code,
            expectedDiagnostics: [],
            disabledDiagnostics: [CompilerDiagnostics.ConsoleApplicationRequiresEntryPoint.Id]);

        verifier.Verify();
    }

    [Fact]
    public void AssignmentToDiscard_DoesNotReport()
    {
        const string code = """
func A(x: int) -> () {
    _ = 42 + x
}
""";

        var verifier = CreateAnalyzerVerifier<UnusedExpressionResultAnalyzer>(
            code,
            expectedDiagnostics: [],
            disabledDiagnostics: [CompilerDiagnostics.ConsoleApplicationRequiresEntryPoint.Id]);

        verifier.Verify();
    }

    [Fact]
    public void ImplicitReturnValue_DoesNotReport()
    {
        const string code = """
func A(x: int) -> int {
    42 + x
}
""";

        var verifier = CreateAnalyzerVerifier<UnusedExpressionResultAnalyzer>(
            code,
            expectedDiagnostics: [],
            disabledDiagnostics: [CompilerDiagnostics.ConsoleApplicationRequiresEntryPoint.Id]);

        verifier.Verify();
    }

    [Fact]
    public void BlockExpressionValue_AssignedToLocal_DoesNotReport()
    {
        const string code = """
func A() -> int {
    let value = {
        let result = 42
        result
    }

    value
}
""";

        var verifier = CreateAnalyzerVerifier<UnusedExpressionResultAnalyzer>(
            code,
            expectedDiagnostics: [],
            disabledDiagnostics: [CompilerDiagnostics.ConsoleApplicationRequiresEntryPoint.Id]);

        verifier.Verify();
    }

    [Fact]
    public void ArrowLambdaBlockValue_DoesNotReport()
    {
        const string code = """
let adjust = (value: int) -> int => {
    let result = value + 1
    result
}
""";

        var verifier = CreateAnalyzerVerifier<UnusedExpressionResultAnalyzer>(
            code,
            expectedDiagnostics: [],
            disabledDiagnostics: [CompilerDiagnostics.ConsoleApplicationRequiresEntryPoint.Id]);

        verifier.Verify();
    }

    [Fact]
    public void ArrowActionBlockTail_ReportsDiagnostic()
    {
        const string code = """
import System.*

func Compute() -> int {
    42
}

let action: Action = () => {
    Compute()
}
""";

        var verifier = CreateAnalyzerVerifier<UnusedExpressionResultAnalyzer>(
            code,
            expectedDiagnostics:
            [
                new DiagnosticResult(UnusedExpressionResultAnalyzer.DiagnosticId)
                    .WithSpan(8, 5, 8, 14)
            ],
            disabledDiagnostics: [CompilerDiagnostics.ConsoleApplicationRequiresEntryPoint.Id]);

        verifier.Verify();
    }

    [Fact]
    public void IfExpressionBranchValues_AssignedToLocal_DoNotReport()
    {
        const string code = """
func A(totalDistance: decimal) -> decimal {
    let averageLitersPer100Km =
        if totalDistance == 0m {
            0m
        } else {
            1m
        }

    averageLitersPer100Km
}
""";

        var verifier = CreateAnalyzerVerifier<UnusedExpressionResultAnalyzer>(
            code,
            expectedDiagnostics: [],
            disabledDiagnostics: [CompilerDiagnostics.ConsoleApplicationRequiresEntryPoint.Id]);

        verifier.Verify();
    }

    [Fact]
    public void MatchExpressionBranchValues_AssignedToLocal_DoNotReport()
    {
        const string code = """
func A(value: int) -> int {
    let result = match value {
        0 => {
            0
        }
        _ => {
            1
        }
    }

    result
}
""";

        var verifier = CreateAnalyzerVerifier<UnusedExpressionResultAnalyzer>(
            code,
            expectedDiagnostics: [],
            disabledDiagnostics: [CompilerDiagnostics.ConsoleApplicationRequiresEntryPoint.Id]);

        verifier.Verify();
    }
}
