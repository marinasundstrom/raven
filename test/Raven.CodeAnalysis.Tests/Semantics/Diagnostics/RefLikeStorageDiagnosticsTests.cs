using Raven.CodeAnalysis.Testing;

namespace Raven.CodeAnalysis.Semantics.Tests;

public sealed class RefLikeStorageDiagnosticsTests : DiagnosticTestBase
{
    [Fact]
    public void RefLikeType_IsAllowedAsLocal()
    {
        const string code = """
        unsafe func Main() -> unit {
            let values: System.Span<int> = stackalloc int[1]
        }
        """;

        CreateVerifier(code).Verify();
    }

    [Fact]
    public void RefLikeType_CannotBeUsedAsClassField()
    {
        const string code = """
        class Container {
            field Values: System.Span<int>
        }
        """;

        var verifier = CreateVerifier(code, [
            new DiagnosticResult(CompilerDiagnostics.RefLikeTypeCannotBeUsedAsField.Id)
                .WithAnySpan()
                .WithArguments("Span<int>", "Container"),
        ]);

        verifier.Verify();
    }

    [Fact]
    public void RefLikeType_CannotBackAutoProperty()
    {
        const string code = """
        class Container {
            val Values: System.Span<int>
        }
        """;

        var verifier = CreateVerifier(code, [
            new DiagnosticResult(CompilerDiagnostics.RefLikeTypeCannotBeUsedAsField.Id)
                .WithAnySpan()
                .WithArguments("Span<int>", "Container"),
        ]);

        verifier.Verify();
    }

    [Theory, Trait("Target", "Shared")]
    [InlineData("System.Span<int>[]")]
    [InlineData("System.Span<int>[]?")]
    [InlineData("System.Collections.Generic.List<System.Span<int>[]>")]
    [InlineData("System.Span<int>[][]")]
    public void RefLikeType_CannotBeUsedAsArrayElement(string type)
    {
        var code = $$"""
        func Consume(values: {{type}}) -> unit {}
        """;

        var verifier = CreateVerifier(code, [
            new DiagnosticResult(CompilerDiagnostics.RefLikeTypeCannotBeUsedAsArrayElement.Id)
                .WithAnySpan()
                .WithArguments("Span<int>"),
        ]);

        verifier.Verify();
    }

    [Fact]
    public void RefLikeLocal_CannotBeCapturedByLambda()
    {
        const string code = """
        unsafe func Main() -> unit {
            let values: System.Span<int> = stackalloc int[1]
            let getLength = () -> int => values.Length
        }
        """;

        var verifier = CreateVerifier(code, [
            new DiagnosticResult(CompilerDiagnostics.RefLikeVariableCannotBeCaptured.Id)
                .WithAnySpan()
                .WithArguments("values", "Span<int>"),
        ]);

        verifier.Verify();
    }

    [Fact]
    public void RefLikeLocal_CannotBeCapturedByLocalFunction()
    {
        const string code = """
        unsafe func Main() -> unit {
            let values: System.Span<int> = stackalloc int[1]

            func GetLength() -> int {
                values.Length
            }
        }
        """;

        var verifier = CreateVerifier(code, [
            new DiagnosticResult(CompilerDiagnostics.RefLikeVariableCannotBeCaptured.Id)
                .WithAnySpan()
                .WithArguments("values", "Span<int>"),
        ]);

        verifier.Verify();
    }

    [Fact]
    public void RefLikeLocal_CannotRemainInScopeAcrossAwait()
    {
        const string code = """
        import System.Threading.Tasks.*

        unsafe async func Run() -> Task {
            let values: System.Span<int> = stackalloc int[1]
            await Task.CompletedTask
        }
        """;

        var verifier = CreateVerifier(code, [
            new DiagnosticResult(CompilerDiagnostics.RefLikeVariableCannotCrossAwait.Id)
                .WithAnySpan()
                .WithArguments("values", "Span<int>"),
        ]);

        verifier.Verify();
    }

    [Fact]
    public void RefLikeLocal_CannotRemainInScopeAcrossAsyncIteration()
    {
        const string code = """
        import System.Collections.Generic.*
        import System.Threading.Tasks.*

        unsafe async func Run(items: IAsyncEnumerable<int>) -> Task {
            let values: System.Span<int> = stackalloc int[1]
            await for item in items {
                _ = item
            }
        }
        """;

        CreateVerifier(code, [
            new DiagnosticResult(CompilerDiagnostics.RefLikeVariableCannotCrossAwait.Id)
                .WithAnySpan()
                .WithArguments("values", "Span<int>"),
        ]).Verify();
    }

    [Fact]
    public void RefLikeLocal_InCompletedNestedScope_IsAllowedBeforeAwait()
    {
        const string code = """
        import System.Threading.Tasks.*

        unsafe async func Run() -> Task {
            {
                let values: System.Span<int> = stackalloc int[1]
                let length = values.Length
            }

            await Task.CompletedTask
        }
        """;

        CreateVerifier(code).Verify();
    }

    [Fact]
    public void RefLikeParameter_CannotBeStoredInAsyncStateMachine()
    {
        const string code = """
        import System.Threading.Tasks.*

        async func Run(values: System.Span<int>) -> Task {
            await Task.CompletedTask
        }
        """;

        var verifier = CreateVerifier(code, [
            new DiagnosticResult(CompilerDiagnostics.RefLikeVariableCannotCrossAwait.Id)
                .WithAnySpan()
                .WithArguments("values", "Span<int>"),
        ]);

        verifier.Verify();
    }

    [Fact]
    public void RefLikeLocal_CannotBeStoredInIteratorStateMachine()
    {
        const string code = """
        import System.Collections.Generic.*

        unsafe func Values() -> IEnumerable<int> {
            let values: System.Span<int> = stackalloc int[1]
            yield values[0]
        }
        """;

        var verifier = CreateVerifier(code, [
            new DiagnosticResult(CompilerDiagnostics.RefLikeVariableCannotBeStoredInIterator.Id)
                .WithAnySpan()
                .WithArguments("values", "Span<int>"),
        ]);

        verifier.Verify();
    }

    [Fact]
    public void RefLikeParameter_CannotBeStoredInIteratorStateMachine()
    {
        const string code = """
        import System.Collections.Generic.*

        func Values(values: System.ReadOnlySpan<int>) -> IEnumerable<int> {
            yield values[0]
        }
        """;

        var verifier = CreateVerifier(code, [
            new DiagnosticResult(CompilerDiagnostics.RefLikeVariableCannotBeStoredInIterator.Id)
                .WithAnySpan()
                .WithArguments("values", "ReadOnlySpan<int>"),
        ]);

        verifier.Verify();
    }
}
