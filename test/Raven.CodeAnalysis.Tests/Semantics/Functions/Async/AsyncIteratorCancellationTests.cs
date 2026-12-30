using System.Linq;

using Raven.CodeAnalysis;
using Raven.CodeAnalysis.Semantics.Tests;

using Xunit;

namespace Raven.CodeAnalysis.Tests.Semantics.Functions.Async;

public sealed class AsyncIteratorCancellationTests : CompilationTestBase
{
    [Fact]
    public void AsyncIterator_WithCancellationTokenParameterWithoutEnumeratorCancellation_ReportsWarning()
    {
        const string source = """
import System.Collections.Generic.*
import System.Threading.*

class C {
    async func Stream(cancellationToken: CancellationToken) -> IAsyncEnumerable<int> {
        yield 1
    }
}
""";

        var (compilation, _) = CreateCompilation(source);
        var diagnostics = compilation.GetDiagnostics();

        var diagnostic = Assert.Single(diagnostics, static d => d.Descriptor == CompilerDiagnostics.EnumeratorCancellationAttributeMissing);
        Assert.Equal(DiagnosticSeverity.Warning, diagnostic.Severity);
    }

    [Fact]
    public void AsyncIterator_WithEnumeratorCancellation_DoesNotReportMissingAttributeWarning()
    {
        const string source = """
import System.Collections.Generic.*
import System.Runtime.CompilerServices.*
import System.Threading.*

class C {
    async func Stream([EnumeratorCancellation] cancellationToken: CancellationToken) -> IAsyncEnumerable<int> {
        yield 1
    }
}
""";

        var (compilation, _) = CreateCompilation(source);
        var diagnostics = compilation.GetDiagnostics();

        Assert.DoesNotContain(diagnostics, static d => d.Descriptor == CompilerDiagnostics.EnumeratorCancellationAttributeMissing);
    }

    [Theory]
    [InlineData(false, false)]
    [InlineData(false, true)]
    [InlineData(true, false)]
    [InlineData(true, true)]
    public void AsyncIterator_ReportsFirstMissingOrSecondMarkedParameter(bool lambda, bool duplicate)
    {
        var marker = duplicate ? "[EnumeratorCancellation] " : "";
        var declaration = lambda
            ? "func Test() { let stream: Func<CancellationToken, CancellationToken, IAsyncEnumerable<int>> = async func "
            : "async func Stream";
        var source = $$"""
            import System.*
            import System.Collections.Generic.*
            import System.Runtime.CompilerServices.*
            import System.Threading.*

            class C {
                {{declaration}}({{marker}}first: CancellationToken, {{marker}}second: CancellationToken) -> IAsyncEnumerable<int> {
                    yield 1
                }
                {{(lambda ? "}" : "")}}
            }
            """;

        var (compilation, _) = CreateCompilation(source);
        var diagnostic = Assert.Single(compilation.GetDiagnostics(), d =>
            d.Descriptor == CompilerDiagnostics.MultipleEnumeratorCancellationParameters ||
            d.Descriptor == CompilerDiagnostics.EnumeratorCancellationAttributeMissing);
        Assert.Equal(duplicate ? CompilerDiagnostics.MultipleEnumeratorCancellationParameters :
            CompilerDiagnostics.EnumeratorCancellationAttributeMissing, diagnostic.Descriptor);
        var span = diagnostic.Location.SourceSpan;
        Assert.Contains(duplicate ? "second" : "first", source.Substring(span.Start, span.Length));
    }
}
