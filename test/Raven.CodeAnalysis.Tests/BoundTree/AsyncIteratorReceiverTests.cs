using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "DotNet")]
public sealed class AsyncIteratorReceiverTests
{
    private readonly NamedTypeSymbol _machine = Named("Core", "Example.Machine");
    private readonly NamedTypeSymbol _iterator = Named("Core", "Example.Iterator");
    private readonly FieldSymbol _capture = Make<FieldSymbol>(SymbolKind.Field, "captured");
    private readonly FieldSymbol _target = Make<FieldSymbol>(SymbolKind.Field, "next");

    public AsyncIteratorReceiverTests()
    {
        Set(_capture, "get_Type", _iterator);
        Set(_capture, "get_ContainingType", _machine);
        Set(_target, "get_Type", _iterator);
        Set(_target, "get_ContainingType", _iterator);
        Set(_target, "get_IsStatic", false);
    }

    private BoundFieldAssignmentExpression Rewrite(BoundExpression? receiver)
    {
        var assignment = new BoundFieldAssignmentExpression(receiver, _target, new BoundSelfExpression(_iterator),
            Named("Core", "System.Unit"), requiresReceiverAddress: true);
        var body = new BoundBlockStatement([new BoundAssignmentStatement(assignment)]);
        var result = new AsyncIteratorReceiverRewriter(_machine, _iterator, _capture).Rewrite(body);
        var statement = Assert.IsType<BoundAssignmentStatement>(Assert.Single(result.Statements));
        return Assert.IsType<BoundFieldAssignmentExpression>(statement.Expression);
    }

    private void AssertCaptured(BoundExpression? expression)
    {
        var access = Assert.IsType<BoundMemberAccessExpression>(expression);
        Assert.Same(_capture, access.Member);
        Assert.Same(_machine, Assert.IsType<BoundSelfExpression>(access.Receiver).Type);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void IteratorSelfUsesTheCaptureAndPreservesReceiverAddress(bool implicitSelf)
    {
        var assignment = Rewrite(implicitSelf ? null : new BoundSelfExpression(_iterator));
        AssertCaptured(assignment.Receiver);
        AssertCaptured(assignment.Right);
        Assert.True(assignment.RequiresReceiverAddress);
    }

    [Fact]
    public void AssignmentToAnotherIteratorKeepsItsReceiver()
    {
        var other = Make<LocalSymbol>(SymbolKind.Local, "other");
        Set(other, "get_Type", _iterator);
        var assignment = Rewrite(new BoundLocalAccess(other));
        Assert.Same(other, Assert.IsType<BoundLocalAccess>(assignment.Receiver).Local);
        AssertCaptured(assignment.Right);
    }

    [Fact]
    public void StaticAssignmentOnlyRewritesTheValue()
    {
        Set(_target, "get_IsStatic", true);
        var assignment = Rewrite(null);
        Assert.Null(assignment.Receiver);
        AssertCaptured(assignment.Right);
    }
}
