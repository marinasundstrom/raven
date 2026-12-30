using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class IteratorMoveNextBodyContractTests
{
    private readonly BoundBinaryRepresentationTests.Services _services = new();
    private readonly MethodSymbol _method = Make<MethodSymbol>(SymbolKind.Method, "MoveNext");
    private readonly FieldSymbol _state = Make<FieldSymbol>(SymbolKind.Field, "state");
    private readonly FieldSymbol _current = Make<FieldSymbol>(SymbolKind.Field, "current");
    private readonly IteratorStateDispatch _dispatch;
    private readonly IteratorMoveNextBody _body;

    public IteratorMoveNextBodyContractTests()
    {
        var machine = Named("Tests", "Enumerator");
        Set(_method, "get_ContainingType", machine);
        Set(_state, "get_Type", _services.GetSpecialType(SpecialType.System_Int32));
        _dispatch = new IteratorStateDispatch(_services, _method, _state);
        _body = new IteratorMoveNextBody(_dispatch, _method, machine, _state, _current,
            _services.GetSpecialType(SpecialType.System_Boolean), _services.GetSpecialType(SpecialType.System_Unit));
    }

    [Fact]
    public void SuspensionStoresCurrentAndResumesWithRunningState()
    {
        var resume = _dispatch.Allocate();
        var value = new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, 42, _state.Type);
        var suspension = _body.Suspend(resume, value);
        var writes = suspension.Statements.OfType<BoundAssignmentStatement>()
            .Select(statement => Assert.IsType<BoundFieldAssignmentExpression>(statement.Expression)).ToArray();
        Assert.Same(_current, writes[0].Field);
        Assert.Same(value, writes[0].Right);
        Assert.Same(_state, writes[1].Field);
        Assert.Equal(resume.Value, Assert.IsType<BoundLiteralExpression>(writes[1].Right).Value);
        var label = Assert.Single(suspension.Statements.OfType<BoundLabeledStatement>());
        Assert.Same(resume.Label, label.Label);
        var reset = Assert.IsType<BoundBlockStatement>(label.Statement);
        var store = Assert.IsType<BoundFieldAssignmentExpression>(Assert.Single(reset.Statements.OfType<BoundAssignmentStatement>()).Expression);
        Assert.Same(_state, store.Field);
        Assert.Equal(-1, Assert.IsType<BoundLiteralExpression>(store.Right).Value);
    }

    [Fact]
    public void CompletionAndSuspensionShareOneProtectedExitOutsideTheBodyScope()
    {
        var suspension = _body.Suspend(_dispatch.Allocate(), new BoundUnitExpression(_services.GetSpecialType(SpecialType.System_Unit)));
        var success = Assert.Single(suspension.Statements.OfType<BoundBlockStatement>());
        var completion = _body.Return(null);
        var resource = Make<LocalSymbol>(SymbolKind.Local, "resource");
        var body = _body.Build(new BoundBlockStatement([suspension, completion], [resource], introduceILScope: false));
        var result = Assert.Single(Assert.Single(body.Statements.OfType<BoundLocalDeclarationStatement>()).Declarators).Local;
        Assert.Same(_method, result.ContainingSymbol);
        Assert.True(result.IsMutable);
        var labels = body.Statements.OfType<BoundLabeledStatement>().ToArray();
        var entry = Assert.IsType<BoundBlockStatement>(labels[0].Statement);
        Assert.False(entry.IntroduceILScope);
        Assert.Same(resource, Assert.Single(entry.LocalsToDispose));
        var exit = Assert.IsType<AsyncProtectedRegionExitLabelSymbol>(labels[1].Label);
        var returnBlock = Assert.IsType<BoundBlockStatement>(labels[1].Statement);
        var returned = Assert.Single(returnBlock.Statements.OfType<BoundReturnStatement>());
        Assert.Same(result, Assert.IsType<BoundLocalAccess>(returned.Expression).Local);
        foreach (var (path, expected) in new[] { (success, true), (completion, false) })
        {
            var assignment = Assert.Single(path.Statements.OfType<BoundAssignmentStatement>());
            var write = Assert.IsType<BoundLocalAssignmentExpression>(assignment.Expression);
            Assert.Same(result, write.Local);
            Assert.Equal(expected, Assert.IsType<BoundLiteralExpression>(write.Right).Value);
            Assert.Same(exit, Assert.Single(path.Statements.OfType<BoundGotoStatement>()).Target);
        }
    }
}
