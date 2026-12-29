using System.Collections.Immutable;

using Raven.CodeAnalysis.Diagnostics;
using Raven.CodeAnalysis.Operations;
using Raven.CodeAnalysis.Syntax;

using Xunit;

namespace Raven.CodeAnalysis.Tests.Diagnostics;

public sealed class AnalyzerOperationEnumeratorTests
{
    [Fact]
    public void VisitsNestedCallsOnceInPreorderAcrossRoots()
    {
        var operations = Enumerate(ImmutableHashSet.Create(OperationKind.Invocation));
        Assert.Equal(["Send(Value())", "Value()", "Send(2)"],
            operations.Select(operation => operation.Syntax.ToString().Trim()));
    }

    [Fact]
    public void StatementOnlyAndMixedRegistrationsAgree()
    {
        var statements = Enumerate(ImmutableHashSet.Create(OperationKind.ExpressionStatement));
        var mixed = Enumerate(ImmutableHashSet.Create(OperationKind.ExpressionStatement, OperationKind.Invocation));
        var expected = statements.Select(operation => operation.Syntax.Span).ToArray();

        Assert.Equal(2, expected.Length);
        Assert.Equal(expected, mixed.Where(operation => operation.Kind == OperationKind.ExpressionStatement)
            .Select(operation => operation.Syntax.Span));
    }

    [Theory]
    [InlineData(OperationKind.ExpressionStatement)]
    [InlineData(OperationKind.Invocation)]
    public void CancellationStopsFurtherCallbacks(OperationKind kind)
    {
        using var cancellation = new CancellationTokenSource();
        using var operations = Enumerate(ImmutableHashSet.Create(kind), cancellation.Token).GetEnumerator();
        Assert.True(operations.MoveNext());
        cancellation.Cancel();
        Assert.ThrowsAny<OperationCanceledException>(() => operations.MoveNext());
    }

    private static IEnumerable<Operation> Enumerate(IImmutableSet<OperationKind> kinds, CancellationToken token = default)
    {
        var tree = SyntaxTree.ParseText("""
            func Value() -> int { return 1 }
            func Send(value: int) -> unit { }
            func First() -> unit {
                Send(Value())
            }
            func Second() -> unit {
                Send(2)
            }
            """);
        var compilation = Compilation.Create("AnalyzerOperations", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        return AnalyzerOperationEnumerator.EnumerateOperations(tree, compilation.GetSemanticModel(tree), kinds, token);
    }
}
