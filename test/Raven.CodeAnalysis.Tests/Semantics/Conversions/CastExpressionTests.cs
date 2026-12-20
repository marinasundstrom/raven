using Raven.CodeAnalysis.Testing;

namespace Raven.CodeAnalysis.Semantics.Tests;

public class CastExpressionTests : DiagnosticTestBase
{
    [Theory]
    [InlineData("let inferred = (double)1")]
    [InlineData("let widened: long = (long)last - first")]
    [InlineData("let fraction: double = ((double)last) / first")]
    [InlineData("let boxed: object = (double)last")]
    public void CastThatDeterminesAnIntermediateOrInferredTypeIsNotRedundant(string declaration)
    {
        CreateVerifier($$"""
            func Calculate(first: int, last: int) -> () {
                {{declaration}}
            }
            """).Verify();
    }

    [Theory]
    [InlineData("func Convert(x: int) -> double => (double)x")]
    [InlineData("func Convert(x: int) -> double { return (double)x }")]
    public void CastToExplicitReturnTypeIsRedundant(string code)
    {
        CreateVerifier(code, [
            new DiagnosticResult(CompilerDiagnostics.RedundantExplicitCast.Id).WithAnySpan().WithArguments("int", "double")
        ]).Verify();
    }

    [Fact]
    public void ExplicitCast_Numeric_ReportsRedundantCastDiagnostic()
    {
        string code = """
        let x: double = (double)1
        """;

        var verifier = CreateVerifier(code, [
            new DiagnosticResult(CompilerDiagnostics.RedundantExplicitCast.Id).WithAnySpan().WithArguments("int", "double")
        ]);
        verifier.Verify();
    }

    [Fact]
    public void ExplicitCast_Invalid_ProducesDiagnostic()
    {
        string code = """
        let s = (string)1
        """;

        var verifier = CreateVerifier(code, [
            new DiagnosticResult(CompilerDiagnostics.CannotConvertFromTypeToType.Id).WithAnySpan().WithArguments("int", "string")
        ]);
        verifier.Verify();
    }

    [Fact]
    public void ExplicitCast_DowncastReferenceType_NoDiagnostic()
    {
        string code = """
        import System.Reflection.*

        let type = typeof(System.String)
        let members = type.GetMembers()
        let first = members[0]
        let method = (MethodInfo)first
        """;

        var verifier = CreateVerifier(code);
        verifier.Verify();
    }

    [Fact]
    public void ExplicitCast_DowncastReferenceType_FullyQualified_NoDiagnostic()
    {
        string code = """
        let type = typeof(System.String)
        let members = type.GetMembers()
        let first = members[0]
        let method = (System.Reflection.MethodInfo)first
        """;

        var verifier = CreateVerifier(code);
        verifier.Verify();
    }

    [Fact]
    public void ExplicitCast_UnionToMemberType_NoDiagnostic()
    {
        const string code = """
        let value: Either<int, string> = 42
        let left = (int)value

        union Either<T1, T2>(T1 | T2)
        """;

        var verifier = CreateVerifier(code);
        verifier.Verify();
    }

    [Fact]
    public void ExplicitCast_WithAdditionalParentheses_ReportsRedundantCastDiagnostic()
    {
        string code = """
        let value: double = ((double)1)
        """;

        var verifier = CreateVerifier(code, [
            new DiagnosticResult(CompilerDiagnostics.RedundantExplicitCast.Id).WithAnySpan().WithArguments("int", "double")
        ]);
        verifier.Verify();
    }
}
