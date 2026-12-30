using Raven.CodeAnalysis.Testing;

namespace Raven.CodeAnalysis.Semantics.Tests;

public class ImportResolutionTest : DiagnosticTestBase
{
    [Theory]
    [InlineData("System.`Collections`.Generic.List<>", "List<int>")]
    [InlineData("System.`Collections`.Generic.Dictionary<,>", "Dictionary<int, string>")]
    public void OpenGenericImportUsesLogicalNamespaceIdentifiers(string import, string type)
    {
        CreateVerifier($"import {import}\n\nlet resolved = typeof({type})").Verify();
    }

    [Fact]
    public void MissingOpenGenericTypeIsDiagnosedEvenWithOmittedArguments()
    {
        CreateVerifier("import System.Missing<,>",
            [new DiagnosticResult("RAV2021").WithSpan(1, 8, 1, 25)]).Verify();
    }

    [Fact]
    public void GenericAliasUsesLogicalIdentifiersAndConstructsTheRequestedType()
    {
        CreateVerifier("""
            alias Numbers = System.`Collections`.Generic.List<int>

            let values: Numbers = Numbers()
            values.Add(1)
            """).Verify();
    }

    [Fact]
    public void OpenGenericImportUsesCurrentNamespaceForUnqualifiedName()
    {
        CreateVerifier("""
            namespace System.Collections.Generic

            import List<>

            let resolved = typeof(List<int>)
            """).Verify();
    }

    [Fact]
    public void NamespaceSystemNotImportedStringNotAvailable_Should_ProduceDiagnostic()
    {
        string testCode =
            """
            String
            """;

        var verifier = CreateVerifier(
                    testCode,
                    [
                         new DiagnosticResult(CompilerDiagnostics.TheNameDoesNotExistInTheCurrentContext.Id).WithSpan(1, 1, 1, 7).WithArguments("String")
                    ]);

        verifier.Verify();
    }

    [Fact]
    public void ImportedNamespaceSystemDoesContainString_ShouldNot_ProduceDiagnostic()
    {
        string testCode =
            """
            import System.*

            let resolvedType = typeof(String)
            """;

        var verifier = CreateVerifier(testCode);

        verifier.Verify();
    }

    [Fact]
    public void NamespaceSystemNotImportedStringInClassNotAvailable_Should_ProduceDiagnostic()
    {
        string testCode =
            """
            class C {
                val field: String
            }
            """;

        var verifier = CreateVerifier(
            testCode,
            [
                new DiagnosticResult(CompilerDiagnostics.TheNameDoesNotExistInTheCurrentContext.Id).WithSpan(2, 16, 2, 22).WithArguments("String")
            ]);

        verifier.Verify();
    }

    [Fact]
    public void GenericListWithCorrectImport_ShouldNot_ProduceDiagnostic()
    {
        string testCode =
            """
            import System.Collections.Generic.*

            let resolvedType = typeof(List<string>)
            """;

        var verifier = CreateVerifier(testCode);

        verifier.Verify();
    }

    [Fact]
    public void FullyQualifiedGenericListWithoutImport_ShouldNot_ProduceDiagnostic()
    {
        string testCode =
            """
            let resolvedType = typeof(System.Collections.Generic.List<string>)
            """;

        var verifier = CreateVerifier(testCode);

        verifier.Verify();
    }

    [Fact]
    public void FullyQualifiedFuncWithMultipleTypeArguments_ShouldNot_ProduceDiagnostic()
    {
        string testCode =
            """
            let resolvedType = typeof(System.Func<int, string>)
            """;

        var verifier = CreateVerifier(testCode);

        verifier.Verify();
    }

    [Fact]
    public void ImportFullyQualifiedOpenGenericType_ShouldNot_ProduceDiagnostic2()
    {
        string testCode =
            """
            import System.Collections.Generic.List<>

            let resolvedType = typeof(List<int>)
            """;

        var verifier = CreateVerifier(testCode);

        verifier.Verify();
    }

    [Fact]
    public void FileScopedNamespaceImportFullyQualifiedOpenGenericType_ShouldNot_ProduceDiagnostic()
    {
        string testCode =
            """
            namespace Samples

            import System.Collections.Generic.List<>

            let resolvedType = typeof(List<int>)
            """;

        var verifier = CreateVerifier(testCode);

        verifier.Verify();
    }

    [Fact]
    public void ImportNamespaceProvidesFuncWithMultipleTypeArguments_ShouldNot_ProduceDiagnostic()
    {
        string testCode =
            """
            import System.*

            let resolvedType = typeof(Func<int, string>)
            """;

        var verifier = CreateVerifier(testCode);

        verifier.Verify();
    }

    [Fact]
    [Trait("Target", "DotNet")]
    public void DotNetOpenGenericFuncImportMakesTypeAvailable()
    {
        CreateVerifier("""
            import System.Func<,>

            let resolved = typeof(Func<int, string>)
            """).Verify();
    }

    [Fact]
    [Trait("Target", "DotNet")]
    public void DotNetOpenGenericFuncImportRejectsTypeUsedAsValue()
    {
        string testCode =
            """
            import System.Func<,>

            Func<int, string>
            """;

        var verifier = CreateVerifier(
            testCode,
            [
                new DiagnosticResult(CompilerDiagnostics.TypeUsedAsValue.Id).WithSpan(3, 1, 3, 18).WithArguments("int -> string")
            ]);

        verifier.Verify();
    }

    [Fact]
    public void OpenGenericTypeWithoutTypeArguments_Should_ProduceDiagnostic()
    {
        string testCode =
            """
            import System.Collections.Generic.*

            var x: List = null
            """;

        var verifier = CreateVerifier(
            testCode,
            [
                new DiagnosticResult("RAV0305").WithSpan(3, 8, 3, 12).WithArguments("List", 1)
            ]);

        verifier.Verify();
    }

    [Fact]
    public void SpecificTypeImport_MakesTypeAvailable()
    {
        string testCode =
            """
            import System.Text.StringBuilder

            let resolvedType = typeof(StringBuilder)
            """;

        var verifier = CreateVerifier(testCode);

        verifier.Verify();
    }

    [Fact]
    public void WildcardImport_MakesAllTypesAvailable()
    {
        string testCode =
            """
            import System.Text.*

            let resolvedType = typeof(StringBuilder)
            """;

        var verifier = CreateVerifier(testCode);

        verifier.Verify();
    }

    [Fact]
    public void WildcardImport_MakesSystemMathMembersAvailable()
    {
        string testCode =
            """
            import System.Math.*

            let pi = PI
            """;

        var verifier = CreateVerifier(testCode);

        verifier.Verify();
    }

    [Fact]
    public void SpecificStaticConstantImport_MakesConstantAvailable()
    {
        string testCode =
            """
            import System.Math.PI

            let pi = PI
            """;

        var verifier = CreateVerifier(testCode);

        verifier.Verify();
    }

    [Fact]
    public void WildcardTypeImport_MakesSourceConstFieldsAvailable()
    {
        string testCode =
            """
            import Constants.*

            let value = Answer

            public static class Constants {
                public const Answer: int = 42
            }
            """;

        var verifier = CreateVerifier(testCode);

        verifier.Verify();
    }

    [Fact]
    public void NamespaceImportWithoutWildcard_Should_ProduceDiagnostic()
    {
        string testCode =
            """
            import System

            String
            """;

        var verifier = CreateVerifier(
            testCode,
            [
                new DiagnosticResult(CompilerDiagnostics.TypeExpectedWithoutWildcard.Id).WithSpan(1, 8, 1, 14),
                new DiagnosticResult(CompilerDiagnostics.TheNameDoesNotExistInTheCurrentContext.Id).WithSpan(3, 1, 3, 7).WithArguments("String"),
            ]);

        verifier.Verify();
    }

    [Fact]
    public void IncompleteNamespaceImportTrailingDot_ShouldNot_ProduceWildcardDiagnostic()
    {
        string testCode =
            """
            import System.
            """;

        var verifier = CreateVerifier(testCode);

        verifier.Verify();
    }

    [Fact]
    public void WildcardTypeImport_MakesStaticMembersAvailable()
    {
        string testCode =
            """
            import System.Console.*

            WriteLine("test")
            """;

        var verifier = CreateVerifier(testCode);

        verifier.Verify();
    }

    [Fact]
    public void WildcardTypeImport_MakesStaticMembersAvailableInTypeMember()
    {
        string testCode =
            """
            import System.Console.*

            class Reporter {
                func Report() {
                    WriteLine("test")
                }
            }
            """;

        var verifier = CreateVerifier(testCode);

        verifier.Verify();
    }

    [Fact]
    public void WildcardTypeImport_FromSourceType_MakesStaticMembersAvailable()
    {
        string testCode =
            """
            import MathHelpers.*

            let value = Increment(1, 2)

            public static class MathHelpers {
                public static func Increment(x: int, amount: int) -> int {
                    return x + amount
                }
            }
            """;

        var verifier = CreateVerifier(testCode);

        verifier.Verify();
    }

    [Fact]
    public void ImportNonNamespaceOrType_Should_ProduceDiagnostic()
    {
        string testCode =
            """
            import System.Console.WriteLine.*
            """;

        var verifier = CreateVerifier(
            testCode,
            [
                new DiagnosticResult("RAV2021").WithSpan(1, 8, 1, 32),
            ]);

        verifier.Verify();
    }
}
