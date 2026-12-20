using Raven.CodeAnalysis.CodeGen.Portable;
using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.CodeGen;

[Trait("Target", "Shared")]
public sealed class LinearArraysTests
{
    private readonly NamedTypeSymbol _type = Named("Core", "Value");

    [Fact]
    public void VectorAccessRequiresExactlyOneIndex()
    {
        var index = new BoundDefaultValueExpression(_type);
        Assert.Null(LinearArrays.SingleIndex([]));
        Assert.Same(index, LinearArrays.SingleIndex([index]));
        Assert.Null(LinearArrays.SingleIndex([index, index]));
        Assert.Same(index, LinearArrays.SingleIndex(Enumerable.Repeat(index, 1)));
    }

    [Fact]
    public void ASecondIndexStopsEnumerationAndDisposesTheIterator()
    {
        bool disposed = false;
        IEnumerable<BoundExpression> Indices()
        {
            try
            {
                yield return new BoundDefaultValueExpression(_type);
                yield return new BoundDefaultValueExpression(_type);
                throw new InvalidOperationException("The vector is already invalid.");
            }
            finally
            {
                disposed = true;
            }
        }

        Assert.Null(LinearArrays.SingleIndex(Indices()));
        Assert.True(disposed);
    }

    [Fact]
    public void LiteralKeepsIndexedStorageAndOrder()
    {
        var first = new BoundDefaultValueExpression(_type);
        var second = new BoundDefaultValueExpression(_type);
        BoundExpression[] array = [first, second];
        var list = new List<BoundExpression>(array);
        Assert.Same(array, LinearArrays.LiteralElements(array, out var comprehension));
        Assert.Null(comprehension);
        Assert.Same(list, LinearArrays.LiteralElements(list, out comprehension));
        Assert.Null(comprehension);
    }

    [Fact]
    public void LazyLiteralIsEvaluatedOnceBeforeLowering()
    {
        var value = new BoundDefaultValueExpression(_type);
        int reads = 0;
        IEnumerable<BoundExpression> Items()
        {
            reads++;
            yield return value;
        }

        var elements = LinearArrays.LiteralElements(Items(), out var comprehension);
        Assert.Null(comprehension);
        Assert.Same(value, Assert.Single(elements!));
        Assert.Same(value, elements![0]);
        Assert.Equal(1, reads);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void OnlyAnIsolatedComprehensionCanUseTheRangePlan(bool spread)
    {
        var value = new BoundDefaultValueExpression(_type);
        var range = new BoundCollectionComprehensionExpression(_type, value,
            Make<LocalSymbol>(SymbolKind.Local, "i"), null, value, _type);
        BoundExpression item = spread ? new BoundSpreadElement(range) : range;
        Assert.Null(LinearArrays.LiteralElements([item], out var comprehension));
        Assert.Same(range, comprehension);
        Assert.Null(LinearArrays.LiteralElements([value, item], out comprehension));
        Assert.Null(comprehension);
        Assert.Null(LinearArrays.LiteralElements([new BoundSpreadElement(value)], out comprehension));
        Assert.Null(comprehension);
    }
}
