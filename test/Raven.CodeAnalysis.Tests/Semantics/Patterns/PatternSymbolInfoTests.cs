using System.Linq;

using Raven.CodeAnalysis;
using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Tests;

using Xunit;

namespace Raven.CodeAnalysis.Semantics.Tests;

public sealed class PatternSymbolInfoTests : CompilationTestBase
{
    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void GetSymbolInfo_MetadataResultIfPattern_UsesConcreteErrorType(bool bindDiagnosticsFirst)
    {
        const string source = """
import System.*
import System.Result.*

class C {
    func Test() {
        let sent: Result<int, string> = Ok(2)
        if let Failure(sendError) = sent {
            Console.WriteLine(sendError)
        }
    }
}
""";
        var (compilation, tree) = CreateCompilation(source, references: TestMetadataReferences.DefaultWithRavenCore);
        if (bindDiagnosticsFirst)
            Assert.DoesNotContain(compilation.GetDiagnostics(), diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);
        var model = compilation.GetSemanticModel(tree);
        var name = tree.GetRoot().DescendantNodes().OfType<NominalDeconstructionPatternSyntax>().Single().Type;

        for (var query = 0; query < 2; query++)
        {
            Assert.True(model.TryGetSymbolInfo(name, out var info));
            var symbol = Assert.IsAssignableFrom<NamedTypeSymbol>(info.Symbol);
            Assert.Equal(SpecialType.System_String, symbol.TypeArguments.Single().SpecialType);
            symbol = Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetSymbolInfo(name).Symbol);
            Assert.Equal("Failure", symbol.Name);
            Assert.Equal(SpecialType.System_String, symbol.TypeArguments.Single().SpecialType);
        }
    }

    [Theory, Trait("Target", "Shared")]
    [InlineData(false)]
    [InlineData(true)]
    public void GetSymbolInfo_InvalidNestedCaseDoesNotBorrowOuterMatchCase(bool diagnosticsFirst)
    {
        const string source = """
            union Status {
                case Ready(value: int)
                case Missing
            }

            union Other {
                case Busy(value: int)
                case Waiting
            }

            func IsReady(outer: Status, inner: Other) -> bool {
                return match outer {
                    .Ready(_) => inner is .Ready(_)
                    _ => false
                }
            }
            """;

        var (compilation, tree) = CreateCompilation(source);
        if (diagnosticsFirst)
            _ = compilation.GetDiagnostics();

        var model = compilation.GetSemanticModel(tree);
        var paths = tree.GetRoot().DescendantNodes().OfType<MemberPatternPathSyntax>().ToArray();
        Assert.Equal(2, paths.Length);
        Assert.Null(model.GetSymbolInfo(paths[1]).Symbol);
        var outer = Assert.IsAssignableFrom<UnionCaseTypeSymbol>(model.GetSymbolInfo(paths[0]).Symbol);
        Assert.Equal("Status", outer.Union.Name);
        Assert.Contains(compilation.GetDiagnostics(), d => d.Id == CompilerDiagnostics.CasePatternCaseNotFound.Id);
        Assert.Null(model.GetSymbolInfo(paths[1]).Symbol);
    }

    [Fact]
    public void GetSymbolInfo_MemberPatternPathInMatchExpression_ResolvesUnionCase()
    {
        const string source = """
union VehicleStatus {
    case Operational(driverName: string)
    case Maintenance(reason: string)
}

func StatusMatches(status: VehicleStatus) -> bool {
    return match status {
        .Operational(_) => true
        _ => false
    }
}
""";

        var (compilation, tree) = CreateCompilation(source);
        compilation.EnsureSetup();
        var diagnostics = compilation.GetDiagnostics();
        Assert.DoesNotContain(diagnostics, diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);

        var model = compilation.GetSemanticModel(tree);
        var memberPatternPath = tree.GetRoot()
            .DescendantNodes()
            .OfType<MemberPatternPathSyntax>()
            .Single(path => path.Identifier.ValueText == "Operational");

        var caseSymbol = Assert.IsAssignableFrom<UnionCaseTypeSymbol>(model.GetSymbolInfo(memberPatternPath).Symbol);
        Assert.Equal("Operational", caseSymbol.Name);
        Assert.Equal("VehicleStatus", caseSymbol.Union.Name);
    }

    [Fact]
    public void GetSymbolInfo_NominalUnionCasePattern_ProjectsGenericCaseFromScrutineeType()
    {
        const string source = """
import Outcome.*

let result: Outcome<int, string> = Ok(2)

match result {
    Ok(let value) => value
    Error(_) => 0
}

union Outcome<T, E> {
    case Ok(value: T)
    case Error(error: E)
}
""";

        var (compilation, tree) = CreateCompilation(source);
        compilation.EnsureSetup();
        var diagnostics = compilation.GetDiagnostics();
        Assert.DoesNotContain(
            diagnostics,
            diagnostic => diagnostic.Severity == DiagnosticSeverity.Error &&
                          diagnostic.Id != CompilerDiagnostics.MatchExpressionNotExhaustive.Id);

        var model = compilation.GetSemanticModel(tree);
        var incompleteErrorPatternName = tree.GetRoot()
            .DescendantNodes()
            .OfType<NominalDeconstructionPatternSyntax>()
            .Select(pattern => Assert.IsType<IdentifierNameSyntax>(pattern.Type))
            .Last(name => name.Identifier.ValueText == "Error");
        var incompleteErrorCase = Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetSymbolInfo(incompleteErrorPatternName).Symbol);
        Assert.Equal("Error", incompleteErrorCase.Name);
        Assert.Equal(SpecialType.System_String, incompleteErrorCase.TypeArguments.Single().SpecialType);

        var patternNames = tree.GetRoot()
            .DescendantNodes()
            .OfType<NominalDeconstructionPatternSyntax>()
            .Select(pattern => Assert.IsType<IdentifierNameSyntax>(pattern.Type))
            .ToDictionary(name => name.Identifier.ValueText);

        var okCase = Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetSymbolInfo(patternNames["Ok"]).Symbol);
        var errorCase = Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetSymbolInfo(patternNames["Error"]).Symbol);

        Assert.Equal("Ok", okCase.Name);
        Assert.Equal(SpecialType.System_Int32, okCase.TypeArguments.Single().SpecialType);
        Assert.Equal("Error", errorCase.Name);
        Assert.Equal(SpecialType.System_String, errorCase.TypeArguments.Single().SpecialType);
    }

    [Fact]
    public void GetSymbolInfo_MetadataResultCasePattern_ProjectsGenericCaseFromScrutineeType()
    {
        const string source = """
import System.Result.*
import System.*

let ok: Result<int, string> = Ok(2)

match ok {
    Ok(let value) => {}
    Failure(_) => {}
}

class C {
    func Test() {
        let localOk: Result<int, string> = Ok(2)

        match localOk {
            Ok(_) => {}
            Failure(_) => {}
        }

        match localOk {
            Failure(_) => {}
        }
    }
}
""";

        var (compilation, tree) = CreateCompilation(source, references: TestMetadataReferences.DefaultWithRavenCore);
        compilation.EnsureSetup();
        var diagnostics = compilation.GetDiagnostics();
        Assert.DoesNotContain(
            diagnostics,
            diagnostic => diagnostic.Severity == DiagnosticSeverity.Error &&
                          diagnostic.Id != CompilerDiagnostics.MatchExpressionNotExhaustive.Id);

        var model = compilation.GetSemanticModel(tree);
        var patternNames = tree.GetRoot()
            .DescendantNodes()
            .OfType<NominalDeconstructionPatternSyntax>()
            .Select(pattern => Assert.IsType<IdentifierNameSyntax>(pattern.Type))
            .GroupBy(name => name.Identifier.ValueText)
            .ToDictionary(group => group.Key, group => group.ToArray());

        foreach (var patternName in patternNames["Ok"])
        {
            var okCase = Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetSymbolInfo(patternName).Symbol);
            Assert.Equal("Ok", okCase.Name);
            Assert.Equal(SpecialType.System_Int32, okCase.TypeArguments.Single().SpecialType);
        }

        foreach (var patternName in patternNames["Failure"])
        {
            var errorCase = Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetSymbolInfo(patternName).Symbol);
            Assert.Equal("Failure", errorCase.Name);
            Assert.Equal(SpecialType.System_String, errorCase.TypeArguments.Single().SpecialType);
        }
    }

    [Fact]
    public void GetSymbolInfo_MetadataResultCasePattern_InClassOnlyCompilation_ProjectsGenericCaseFromScrutineeType()
    {
        const string source = """
import System.Result.*
import System.*

class C {
    func Test() {
        let ok: Result<int, string> = Ok(2)

        match ok {
            Failure(_) => {}
        }
    }
}
""";

        var (compilation, tree) = CreateCompilation(source, references: TestMetadataReferences.DefaultWithRavenCore);
        compilation.EnsureSetup();
        var diagnostics = compilation.GetDiagnostics();
        Assert.DoesNotContain(
            diagnostics,
            diagnostic => diagnostic.Severity == DiagnosticSeverity.Error &&
                          diagnostic.Id != CompilerDiagnostics.MatchExpressionNotExhaustive.Id);

        var model = compilation.GetSemanticModel(tree);
        var matchStatement = tree.GetRoot()
            .DescendantNodes()
            .OfType<MatchStatementSyntax>()
            .Single();
        var scrutineeSymbol = Assert.IsAssignableFrom<LocalSymbol>(model.GetSymbolInfo(matchStatement.Expression).Symbol);
        Assert.Equal("Result<int, string>", scrutineeSymbol.Type.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat));

        var errorPatternName = tree.GetRoot()
            .DescendantNodes()
            .OfType<NominalDeconstructionPatternSyntax>()
            .Select(pattern => Assert.IsType<IdentifierNameSyntax>(pattern.Type))
            .Single(name => name.Identifier.ValueText == "Failure");

        var errorCase = Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetSymbolInfo(errorPatternName).Symbol);
        Assert.Equal("Failure", errorCase.Name);
        Assert.Equal(SpecialType.System_String, errorCase.TypeArguments.Single().SpecialType);
    }

    [Fact]
    public void GetSymbolInfo_OpenGenericTypePattern_ProjectsFromScrutineeType()
    {
        const string source = """
let value: Box<int> = Box<int>()

if value is Box box {
}

class Box<T> {}
""";

        var (compilation, tree) = CreateCompilation(source);
        compilation.EnsureSetup();
        var diagnostics = compilation.GetDiagnostics();
        Assert.DoesNotContain(diagnostics, diagnostic => diagnostic.Severity == DiagnosticSeverity.Error);

        var model = compilation.GetSemanticModel(tree);
        var patternType = tree.GetRoot()
            .DescendantNodes()
            .OfType<DeclarationPatternSyntax>()
            .Select(pattern => Assert.IsType<IdentifierNameSyntax>(pattern.Type))
            .Single(identifier => identifier.Identifier.ValueText == "Box");

        var boxType = Assert.IsAssignableFrom<NamedTypeSymbol>(model.GetSymbolInfo(patternType).Symbol);
        Assert.Equal("Box", boxType.Name);
        Assert.Equal(SpecialType.System_Int32, boxType.TypeArguments.Single().SpecialType);
    }

    [Theory, Trait("Target", "DotNet")]
    [InlineData(false)]
    [InlineData(true)]
    public void DotNet_GetSymbolInfo_QualifiedEnumConstantInIsPattern_ResolvesEnumMember(bool bindDiagnosticsFirst)
    {
        const string source = """
import System.Text.Json.*

func Test(element: JsonElement) -> bool {
    return element.ValueKind is JsonValueKind.Array
}
""";

        var (compilation, tree) = CreateCompilation(source);
        if (bindDiagnosticsFirst)
            _ = compilation.GetDiagnostics();

        var model = compilation.GetSemanticModel(tree);
        var memberName = tree.GetRoot()
            .DescendantNodes()
            .OfType<IdentifierNameSyntax>()
            .Single(identifier => identifier.Identifier.ValueText == "Array");

        var field = Assert.IsAssignableFrom<FieldSymbol>(model.GetSymbolInfo(memberName).Symbol);
        Assert.Equal("Array", field.Name);
        Assert.Equal("JsonValueKind", field.ContainingType.Name);
        Assert.Equal(TypeKind.Enum, field.ContainingType.TypeKind);
        Assert.DoesNotContain(compilation.GetDiagnostics(),
            diagnostic => diagnostic.Severity == DiagnosticSeverity.Error && diagnostic.Id != "RAV1014");
        Assert.True(SymbolEqualityComparer.Default.Equals(field, model.GetSymbolInfo(memberName).Symbol));
    }
}
