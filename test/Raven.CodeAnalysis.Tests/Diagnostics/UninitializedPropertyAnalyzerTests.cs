using Raven.CodeAnalysis.Diagnostics;
using Raven.CodeAnalysis.Testing;

namespace Raven.CodeAnalysis.Tests.Diagnostics;

public class UninitializedPropertyAnalyzerTests : AnalyzerTestBase
{
    [Theory]
    [InlineData("abstract val Value: int { get; }")]
    [InlineData("abstract var Value: int { get; set; }")]
    [InlineData("abstract val Value: int")]
    [InlineData("abstract var Value: int")]
    public void AbstractPropertyHasNoStorageToInitialize(string declaration)
    {
        CreateAnalyzerVerifier<UninitializedPropertyAnalyzer>(
            "abstract class Contract { " + declaration + " }",
            disabledDiagnostics: [CompilerDiagnostics.ConsoleApplicationRequiresEntryPoint.Id]).Verify();
    }

    [Theory]
    [MemberData(nameof(MemberInitializationContractTests.ConstructorPaths), MemberType = typeof(MemberInitializationContractTests))]
    public void InitializationRequiresEveryNormalConstructorPath(string constructors, bool reportsDiagnostic)
    {
        var code = "class C {\n    var Name: string { get; set; }\n    " + constructors + "\n}";
        var expected = reportsDiagnostic
            ? new[] { new DiagnosticResult(UninitializedPropertyAnalyzer.DiagnosticId)
                .WithSpan(2, 9, 2, 13).WithArguments("Name") }
            : [];
        CreateAnalyzerVerifier<UninitializedPropertyAnalyzer>(code,
            expectedDiagnostics: expected,
            disabledDiagnostics: [CompilerDiagnostics.ConsoleApplicationRequiresEntryPoint.Id]).Verify();
    }

    [Theory]
    [InlineData("init(value: char) { stored = value }", false)]
    [InlineData("init(value: char) { stored = value }\ninit() { }", true)]
    [InlineData("init(value: char, assign: bool) { if assign { stored = value } }", true)]
    public void PrivateMutableStorage_UsesInitializationDiagnostic(string constructors, bool reportsDiagnostic)
    {
        var code = "class CharacterBox {\n    private var stored: char\n" + constructors +
            "\n    val Value: char => stored\n}";
        var expected = reportsDiagnostic
            ? new[] { new DiagnosticResult(UninitializedPropertyAnalyzer.DiagnosticId)
                .WithSpan(2, 17, 2, 23).WithArguments("stored") }
            : [];
        CreateAnalyzerVerifier<UninitializedPropertyAnalyzer>(code,
            expectedDiagnostics: expected,
            disabledDiagnostics: [CompilerDiagnostics.ConsoleApplicationRequiresEntryPoint.Id]).Verify();
    }

    [Theory]
    [InlineData("Name = \"other\"", false)]
    [InlineData("", true)]
    public void PartialTypeChecksConstructorsInEveryPart(string otherBody, bool reportsDiagnostic)
    {
        var code = "partial class C {\n    var Name: string { get; set; }\n    init() { Name = \"ok\" }\n}\n" +
            "partial class C { init(value: int) { " + otherBody + " } }";
        var expected = reportsDiagnostic
            ? new[] { new DiagnosticResult(UninitializedPropertyAnalyzer.DiagnosticId)
                .WithSpan(2, 9, 2, 13).WithArguments("Name") }
            : [];
        CreateAnalyzerVerifier<UninitializedPropertyAnalyzer>(code,
            expectedDiagnostics: expected,
            disabledDiagnostics: [CompilerDiagnostics.ConsoleApplicationRequiresEntryPoint.Id]).Verify();
    }

    [Fact]
    public void PropertyWithoutInitializerOrConstructorAssignment_ReportsDiagnostic()
    {
        const string code = """
class C {
    var Name: string { get; set; }
}
""";

        var verifier = CreateAnalyzerVerifier<UninitializedPropertyAnalyzer>(
            code,
            expectedDiagnostics: [
                new DiagnosticResult(UninitializedPropertyAnalyzer.DiagnosticId)
                    .WithSpan(2, 9, 2, 13)
                    .WithArguments("Name")
            ],
            disabledDiagnostics: [CompilerDiagnostics.ConsoleApplicationRequiresEntryPoint.Id]);

        verifier.Verify();
    }

    [Fact]
    public void PrivateStoredValPropertyWithoutInitializerOrConstructorAssignment_ReportsDiagnostic()
    {
        const string code = """
class UiStackPanel {
}

class UiWindow {
    private val title: string

    init(content: UiStackPanel, title: string) {
        Content = content
    }

    val Content: UiStackPanel
    val Title: string => title
}
""";

        var verifier = CreateAnalyzerVerifier<UninitializedPropertyAnalyzer>(
            code,
            expectedDiagnostics: [
                new DiagnosticResult(UninitializedPropertyAnalyzer.DiagnosticId)
                    .WithSpan(5, 17, 5, 22)
                    .WithArguments("title")
            ],
            disabledDiagnostics: [
                CompilerDiagnostics.ConsoleApplicationRequiresEntryPoint.Id,
                UnusedParameterAnalyzer.DiagnosticId
            ]);

        verifier.Verify();
    }

    [Theory]
    [InlineData("val")]
    [InlineData("var")]
    public void GenericStorageAssignedThroughSelfIsInitialized(string storage)
    {
        var code = $$"""
            class Box<T> {
                private {{storage}} item: T

                init(item: T) {
                    self.item = item
                }

                val Value: T => item
            }
            """;

        CreateAnalyzerVerifier<UninitializedPropertyAnalyzer>(code,
            disabledDiagnostics: [CompilerDiagnostics.ConsoleApplicationRequiresEntryPoint.Id]).Verify();
    }

    [Fact]
    public void AssigningAnotherGenericInstanceDoesNotInitializeSelf()
    {
        const string code = """
            class Box<T> {
                var Item: T { get; set; }
                init(other: Box<T>, item: T) {
                    other.Item = item
                }
            }
            """;

        CreateAnalyzerVerifier<UninitializedPropertyAnalyzer>(code,
            expectedDiagnostics: [new DiagnosticResult(UninitializedPropertyAnalyzer.DiagnosticId)
                .WithSpan(2, 9, 2, 13).WithArguments("Item")],
            disabledDiagnostics: [CompilerDiagnostics.ConsoleApplicationRequiresEntryPoint.Id]).Verify();
    }

    [Fact]
    public void PrivateStoredValPropertyAssignedInConstructor_NoDiagnostic()
    {
        const string code = """
class UiWindow {
    private val title: string

    init(title: string) {
        self.title = title
    }

    val Title: string => title
}
""";

        var verifier = CreateAnalyzerVerifier<UninitializedPropertyAnalyzer>(
            code,
            expectedDiagnostics: [],
            disabledDiagnostics: [
                CompilerDiagnostics.ConsoleApplicationRequiresEntryPoint.Id,
                UnusedParameterAnalyzer.DiagnosticId
            ]);

        verifier.Verify();
    }

    [Fact]
    public void PropertyWithInitializer_NoDiagnostic()
    {
        const string code = """
class C {
    var Name: string { get; set; } = "ok"
}
""";

        var verifier = CreateAnalyzerVerifier<UninitializedPropertyAnalyzer>(
            code,
            expectedDiagnostics: [],
            disabledDiagnostics: [CompilerDiagnostics.ConsoleApplicationRequiresEntryPoint.Id]);

        verifier.Verify();
    }

    [Fact]
    public void PropertyAssignedInConstructor_NoDiagnostic()
    {
        const string code = """
class C {
    var Name: string { get; set; }

    init() {
        Name = "ok"
    }
}
""";

        var verifier = CreateAnalyzerVerifier<UninitializedPropertyAnalyzer>(
            code,
            expectedDiagnostics: [],
            disabledDiagnostics: [CompilerDiagnostics.ConsoleApplicationRequiresEntryPoint.Id]);

        verifier.Verify();
    }

    [Fact]
    public void RequiredProperty_NoDiagnostic()
    {
        const string code = """
class C {
    required var Name: string { get; set; }
}
""";

        var verifier = CreateAnalyzerVerifier<UninitializedPropertyAnalyzer>(
            code,
            expectedDiagnostics: [],
            disabledDiagnostics: [CompilerDiagnostics.ConsoleApplicationRequiresEntryPoint.Id]);

        verifier.Verify();
    }

    [Fact]
    public void PropertyWithExplicitGetterImplementation_NoDiagnostic()
    {
        const string code = """
class C {
    val Name: string {
        get => "ok"
    }
}
""";

        var verifier = CreateAnalyzerVerifier<UninitializedPropertyAnalyzer>(
            code,
            expectedDiagnostics: [],
            disabledDiagnostics: [CompilerDiagnostics.ConsoleApplicationRequiresEntryPoint.Id]);

        verifier.Verify();
    }

    [Fact]
    public void PropertyWithExplicitGetterBlockImplementation_NoDiagnostic()
    {
        const string code = """
class C {
    val Name: string {
        get {
            "ok"
        }
    }
}
""";

        var verifier = CreateAnalyzerVerifier<UninitializedPropertyAnalyzer>(
            code,
            expectedDiagnostics: [],
            disabledDiagnostics: [CompilerDiagnostics.ConsoleApplicationRequiresEntryPoint.Id]);

        verifier.Verify();
    }

    [Fact]
    public void PropertyAssignedInPrimaryInitializerBlock_NoDiagnostic()
    {
        const string code = """
class C(name: string) {
    {
        Score = 1
    }

    var Score: int { get; set; }
}
""";

        var verifier = CreateAnalyzerVerifier<UninitializedPropertyAnalyzer>(
            code,
            expectedDiagnostics: [],
            disabledDiagnostics: [CompilerDiagnostics.ConsoleApplicationRequiresEntryPoint.Id]);

        verifier.Verify();
    }
}
