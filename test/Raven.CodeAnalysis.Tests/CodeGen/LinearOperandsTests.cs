using System.Collections.Immutable;

using Raven.CodeAnalysis.CodeGen.Portable;
using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.CodeGen;

[Trait("Target", "Shared")]
public sealed class LinearOperandsTests
{
    private readonly NamedTypeSymbol _type = Named("Core", "Value");

    private static MethodSymbol Method(bool isStatic, params RefKind[] kinds)
    {
        var method = Make<MethodSymbol>(SymbolKind.Method, "Run");
        Set(method, "get_IsStatic", isStatic);
        Set(method, "get_Parameters", kinds.Select(kind =>
        {
            var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, "arg");
            Set(parameter, "get_RefKind", kind);
            return parameter;
        }).ToImmutableArray());
        return method;
    }

    [Fact]
    public void BlockInALaterArgumentNeedsAnEmptyStack()
    {
        var first = new BoundDefaultValueExpression(_type);
        var second = new BoundParenthesizedExpression(new BoundBlockExpression([], _type));
        var method = Method(true, RefKind.None, RefKind.None);
        Assert.True(LinearOperands.NeedsSpill(method, null, [first, second]));
        Assert.False(LinearOperands.NeedsSpill(method, null, [first, first]));
        Assert.False(LinearOperands.NeedsSpill(Method(true), null, []));
    }

    [Fact]
    public void FirstStaticArgumentAlreadyHasAnEmptyStack()
    {
        var first = new BoundParenthesizedExpression(new BoundBlockExpression([], _type));
        var last = new BoundDefaultValueExpression(_type);
        Assert.False(LinearOperands.NeedsSpill(Method(true, RefKind.None), null, [first]));
        Assert.False(LinearOperands.NeedsSpill(Method(true, RefKind.None, RefKind.None), null, [first, last]));
        Assert.True(LinearOperands.NeedsSpill(Method(true, RefKind.None, RefKind.None), null, [first, first]));
    }

    [Fact]
    public void NestedFunctionOwnsItsOwnExits()
    {
        var method = Method(true, RefKind.None, RefKind.None);
        var lambda = new BoundFunctionExpression([], _type, new BoundBlockExpression([], _type), method, _type, [], []);
        Assert.False(LinearOperands.NeedsSpill(method, null, [new BoundDefaultValueExpression(_type), lambda]));
    }

    [Theory]
    [InlineData(RefKind.Ref)]
    [InlineData(RefKind.Out)]
    [InlineData(RefKind.In)]
    public void ManagedReferenceArgumentsCannotBeCopiedToValueSlots(RefKind kind)
    {
        var method = Method(true, kind, RefKind.None);
        Assert.False(LinearOperands.NeedsSpill(method, null,
            [new BoundDefaultValueExpression(_type), new BoundBlockExpression([], _type)]));
    }

    [Fact]
    public void OnlyKnownReferenceReceiversCanBeSpilled()
    {
        var method = Method(false, RefKind.None);
        BoundExpression[] args = [new BoundBlockExpression([], _type)];
        Assert.False(LinearOperands.NeedsSpill(method, null, args));
        Assert.False(LinearOperands.NeedsSpill(method, new BoundEmptyCollectionExpression(), args));
        Set(_type, "get_IsReferenceType", false);
        var receiver = new BoundDefaultValueExpression(_type);
        Assert.False(LinearOperands.NeedsSpill(method, receiver, args));
        Set(_type, "get_IsReferenceType", true);
        Assert.True(LinearOperands.NeedsSpill(method, receiver, args));
    }
}
