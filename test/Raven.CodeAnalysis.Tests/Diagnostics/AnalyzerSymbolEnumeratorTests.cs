using System.Collections.Immutable;

using Raven.CodeAnalysis.Diagnostics;
using Raven.CodeAnalysis.Syntax;

using Xunit;

namespace Raven.CodeAnalysis.Tests.Diagnostics;

public sealed class AnalyzerSymbolEnumeratorTests
{
    [Fact]
    public void RequestedDeclarationsFollowSourceOrder()
    {
        var (tree, model) = CreateModel();
        var symbols = AnalyzerSymbolEnumerator.EnumerateSymbols(tree, model,
            ImmutableHashSet.Create(SymbolKind.Type, SymbolKind.Parameter), CancellationToken.None);

        Assert.Equal(["Box", "value", "other"], symbols.Select(symbol => symbol.Name));
    }

    [Fact]
    public void CancellationBetweenDeclarationsStopsEnumeration()
    {
        var (tree, model) = CreateModel();
        using var cancellation = new CancellationTokenSource();
        using var symbols = AnalyzerSymbolEnumerator.EnumerateSymbols(tree, model,
            ImmutableHashSet.Create(SymbolKind.Method), cancellation.Token).GetEnumerator();

        Assert.True(symbols.MoveNext());
        Assert.Equal("First", symbols.Current.Name);
        cancellation.Cancel();
        Assert.ThrowsAny<OperationCanceledException>(() => symbols.MoveNext());
    }

    [Fact]
    public void FieldActionsIncludeEnumConstantsInDeclarationOrder()
    {
        var tree = SyntaxTree.ParseText("enum Color { Red = 1, Blue = 2 }");
        var compilation = Compilation.Create("EnumFields", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var symbols = AnalyzerSymbolEnumerator.EnumerateSymbols(tree, compilation.GetSemanticModel(tree),
            ImmutableHashSet.Create(SymbolKind.Field), CancellationToken.None);

        Assert.Equal(["Red", "Blue"], symbols.Select(symbol => symbol.Name));
    }

    private static (SyntaxTree Tree, SemanticModel Model) CreateModel()
    {
        var tree = SyntaxTree.ParseText("""
            class Box {
                func First(value: int) -> unit { }
                func Second(other: int) -> unit { }
            }
            """);
        var compilation = Compilation.Create("AnalyzerSymbols", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        return (tree, compilation.GetSemanticModel(tree));
    }
}
