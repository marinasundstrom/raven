using Raven.CodeAnalysis.CodeGen.Portable;
using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.CodeGen;

[Trait("Target", "Shared")]
public sealed class LinearBodyPreparationTests
{
    private sealed class Source(BoundBlockStatement? synthesized, BoundBlockStatement? lowered) : LinearBodySource
    {
        public int SynthesizedRequests { get; private set; }

        public List<BoundTreeView> Views { get; } = [];

        public TypeSymbol UnitType => throw new InvalidOperationException("Only constructors request Unit.");

        public BoundBlockStatement? SynthesizedBody(MethodSymbol method)
        {
            SynthesizedRequests++;
            return synthesized;
        }

        public BoundBlockStatement? Block(SyntaxNode syntax, BoundTreeView view)
        {
            Views.Add(view);
            return view == BoundTreeView.Lowered ? lowered : null;
        }
    }

    private static MethodSymbol Method(PropertySymbol? property = null)
    {
        var method = Make<MethodSymbol>(SymbolKind.Method, "Read");
        Set(method, "get_MethodKind", MethodKind.Ordinary);
        Set(method, "get_AssociatedSymbol", property);
        return method;
    }

    [Fact]
    public void PreparedAndSynthesizedBodiesSkipSyntaxLookup()
    {
        var prepared = new BoundBlockStatement([]);
        var synthesized = new BoundBlockStatement([]);
        var source = new Source(synthesized, null);
        var syntax = SyntaxFactory.IdentifierName("Read");
        var method = Method();
        var result = LinearBodyPreparation.Create(source, method, syntax, prepared, null, null);
        Assert.Same(prepared, result.Body);
        Assert.Null(result.BeforeBase);
        Assert.Equal(0, source.SynthesizedRequests);
        Assert.Same(synthesized, LinearBodyPreparation.Create(source, method, syntax, null, null, null).Body);
        Assert.Equal(1, source.SynthesizedRequests);
        Assert.Empty(source.Views);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void OnlyExtensionAccessorsProbeOriginalBeforeLoweredBlock(bool extension)
    {
        var lowered = new BoundBlockStatement([]);
        var source = new Source(null, lowered);
        var property = Make<PropertySymbol>(SymbolKind.Property, "Value");
        Set(property, "get_IsExtensionProperty", extension);
        var result = LinearBodyPreparation.Create(source, Method(property), SyntaxFactory.IdentifierName("Read"), null, null, null);
        Assert.Same(lowered, result.Body);
        Assert.Equal(1, source.SynthesizedRequests);
        Assert.Equal<BoundTreeView>(extension ? [BoundTreeView.Original, BoundTreeView.Lowered] : [BoundTreeView.Lowered], source.Views);
    }

    [Fact]
    public void MissingArrowBlockCannotUseAnUnrelatedLoweredView()
    {
        var source = new Source(null, new BoundBlockStatement([]));
        var syntax = SyntaxFactory.ArrowExpressionClause(SyntaxFactory.IdentifierName("value"));
        var result = LinearBodyPreparation.Create(source, Method(), syntax, null, null, null);
        Assert.Null(result.Body);
        Assert.Null(result.BeforeBase);
        Assert.Equal([BoundTreeView.Original], source.Views);
    }
}
