using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

using Services = Raven.CodeAnalysis.Tests.BoundTree.ElementAssignmentBindingTests.Services;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class VariableAssignmentBindingTests
{
    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void CompoundWriteReadsElementAndStoresThroughSameReference(bool explicitDereference)
    {
        var host = new Services();
        var reference = Local(new RefTypeSymbol(host.Item), false);
        var store = Assert.IsType<BoundByRefAssignmentExpression>(Bind(host,
            explicitDereference ? new BoundDereferenceExpression(reference, host.Item) : reference, true));
        Assert.Same(reference, store.Reference);
        Assert.Same(reference, Assert.IsType<BoundDereferenceExpression>(host.Input).Reference);
        Assert.Same(host.Item, host.Target);
        Assert.Equal(1, host.RightCount);
    }

    [Theory]
    [InlineData(RefKind.Ref)]
    [InlineData(RefKind.Out)]
    [InlineData(RefKind.None)]
    public void ParameterReadsUseParameterDirectly(RefKind kind)
    {
        var host = new Services();
        var access = Parameter(host.Item, kind, true);
        var result = Bind(host, access, true);
        Assert.Same(host.Item, host.Target);
        Assert.Same(access, host.Input);
        if (kind == RefKind.None)
            Assert.Same(access.Parameter, Assert.IsType<BoundParameterAssignmentExpression>(result).Parameter);
        else
            Assert.Same(access, Assert.IsType<BoundByRefAssignmentExpression>(result).Reference);
    }

    [Theory]
    [InlineData(false, false)]
    [InlineData(true, false)]
    [InlineData(false, true)]
    [InlineData(true, true)]
    public void ImmutableStorageRetainsDiagnosticOrder(bool parameter, bool compound)
    {
        var host = new Services();
        BoundExpression left = parameter ? Parameter(host.Item, RefKind.In, false) : Local(host.Item, false);
        Assert.IsType<BoundErrorExpression>(Bind(host, left, compound));
        Assert.Equal("RAV0027", Assert.Single(host.Diagnostics.AsEnumerable()).Id);
        Assert.Equal(parameter && !compound ? 0 : 1, host.RightCount);
        Assert.Null(host.Input);
    }

    [Fact]
    public void EmptyCollectionUsesLocalTypeWithoutRebinding()
    {
        var host = new Services();
        var local = Local(host.Owner, true);
        var result = Bind(host, local, false, new BoundEmptyCollectionExpression(host.ErrorType));
        var store = Assert.IsType<BoundLocalAssignmentExpression>(result);
        Assert.Same(host.Owner, Assert.IsType<BoundEmptyCollectionExpression>(store.Right).Type);
        Assert.Equal(0, host.RightCount);
        Assert.Null(host.Input);
    }

    private static BoundExpression Bind(Services host, BoundExpression left, bool compound, BoundExpression? supplied = null)
    {
        var syntax = SyntaxTree.ParseText("x = value").GetRoot().DescendantNodes().OfType<IdentifierNameSyntax>().First();
        return VariableAssignmentBinding.Bind(host, host.Diagnostics, left, syntax, syntax, syntax,
            compound ? SyntaxKind.PlusToken : SyntaxKind.None, supplied);
    }

    private static BoundLocalAccess Local(TypeSymbol type, bool mutable)
    {
        var symbol = Make<LocalSymbol>(SymbolKind.Local, "x");
        Set(symbol, "get_Type", type);
        Set(symbol, "get_IsMutable", mutable);
        return new BoundLocalAccess(symbol);
    }

    private static BoundParameterAccess Parameter(TypeSymbol type, RefKind kind, bool mutable)
    {
        var symbol = Make<ParameterSymbol>(SymbolKind.Parameter, "x");
        Set(symbol, "get_Type", kind is RefKind.Ref or RefKind.Out ? new RefTypeSymbol(type) : type);
        Set(symbol, "get_RefKind", kind);
        Set(symbol, "get_IsMutable", mutable);
        return new BoundParameterAccess(symbol);
    }
}
