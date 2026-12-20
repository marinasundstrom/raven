using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "DotNet")]
public sealed class AsyncStateDispatchTests
{
    private readonly PortableLoopLoweringContractTests.Services _operators = new();
    private readonly MethodSymbol _owner = Make<MethodSymbol>(SymbolKind.Method, "MoveNext");
    private readonly List<BoundStatement> _prologue = [];

    public AsyncStateDispatchTests()
    {
        Set(_owner, "get_DeclaringSyntaxReferences", ImmutableArray<SyntaxReference>.Empty);
        Set(_owner, "get_Locations", ImmutableArray<Location>.Empty);
        Set(_owner, "get_Parameters", ImmutableArray<ParameterSymbol>.Empty);
        Set(_owner, "get_Arity", 0);
        Set(_owner, "get_TypeArguments", ImmutableArray<TypeSymbol>.Empty);
        Set(_owner, "get_MethodKind", MethodKind.Ordinary);
        Set(_owner, "get_ReturnType", _operators.GetSpecialType(SpecialType.System_Unit));
    }

    private LabelSymbol Label(string name) => new LabelSymbolImplementation(name, _owner, null, null, [Location.None], []);

    private BoundBlockStatement Rewrite(BoundBlockStatement body, params ImmutableArray<AsyncResumePoint> points)
    {
        var field = Make<FieldSymbol>(SymbolKind.Field, "state");
        Set(field, "get_Type", _operators.GetSpecialType(SpecialType.System_Int32));
        return AsyncStateDispatch.Rewrite(_operators, _owner, field, body, Label("entry"), points, _prologue);
    }

    private static LabelSymbol Target(BoundStatement branch)
    {
        var then = Assert.IsType<BoundBlockStatement>(Assert.IsType<BoundIfStatement>(branch).ThenNode);
        return Assert.IsType<BoundGotoStatement>(Assert.Single(then.Statements)).Target;
    }

    [Fact]
    public void GuardRemappingFollowsRewritesAndPreservesTheOriginalPath()
    {
        var label = Label("resume");
        var outer = new BoundBlockStatement([]);
        var placeholder = new BoundBlockStatement([]);
        var intermediate = new BoundBlockStatement([]);
        var final = new BoundBlockStatement([]);
        ImmutableArray<BoundBlockStatement> original = [placeholder, outer, intermediate];
        List<AsyncResumePoint> points = [new(7, label, original)];
        AsyncStateDispatch.RemapGuards(points, new Dictionary<BoundBlockStatement, BoundBlockStatement>(ReferenceEqualityComparer.Instance)
        {
            [placeholder] = intermediate,
            [intermediate] = final,
            [final] = final
        });

        var point = Assert.Single(points);
        Assert.Equal(7, point.State);
        Assert.Same(label, point.Label);
        Assert.Same(final, point.GuardPath[0]);
        Assert.Same(outer, point.GuardPath[1]);
        Assert.Same(final, point.GuardPath[2]);
        Assert.Same(placeholder, original[0]);
        Assert.Same(intermediate, original[2]);
    }

    [Fact]
    public void GuardRemappingReusesUnchangedPathsAndSkipsMissingPaths()
    {
        var guard = new BoundBlockStatement([]);
        ImmutableArray<BoundBlockStatement> path = [guard];
        List<AsyncResumePoint> points = [new(0, Label("none"), default), new(1, Label("empty"), []), new(2, Label("same"), path)];
        AsyncStateDispatch.RemapGuards(points, new Dictionary<BoundBlockStatement, BoundBlockStatement> { [guard] = guard });
        Assert.True(points[0].GuardPath.IsDefault);
        Assert.True(points[1].GuardPath.IsEmpty);
        Assert.True(points[2].GuardPath == path);
    }

    [Fact]
    public void NoSuspensionKeepsBodyAndUsesTheInitialEntry()
    {
        var body = new BoundBlockStatement([]);
        Assert.Same(body, Rewrite(body));
        Assert.Same(Target(_prologue[0]), Assert.IsType<BoundGotoStatement>(_prologue[1]).Target);
    }

    [Fact]
    public void ResumePreservesStatementAndExpressionScopesAndCleanupLocals()
    {
        var label = Label("resume");
        var local = Make<LocalSymbol>(SymbolKind.Local, "resource");
        var unit = _operators.GetSpecialType(SpecialType.System_Unit);
        var expression = new BoundBlockExpression([new BoundLabeledStatement(label, new BoundBlockStatement([]))],
            unit, [local], introduceILScope: false);
        var body = new BoundBlockStatement([new BoundExpressionStatement(expression)], [local], introduceILScope: false);
        var result = Rewrite(body, new AsyncResumePoint(0, label, []));
        var statement = Assert.IsType<BoundExpressionStatement>(Assert.Single(result.Statements));
        var block = Assert.IsType<BoundBlockExpression>(statement.Expression);
        Assert.Same(label, Target(block.Statements.First()));
        Assert.Same(local, Assert.Single(block.LocalsToDispose));
        Assert.Same(local, Assert.Single(result.LocalsToDispose));
        Assert.False(result.IntroduceILScope);
        Assert.False(block.IntroduceILScope);
    }

    [Fact]
    public void NestedRegionsShareAnOuterEntryAndUseFinalGuardBlocks()
    {
        var first = Label("first");
        var second = Label("second");
        var inner = new BoundTryStatement(new BoundBlockStatement([new BoundLabeledStatement(second, new BoundBlockStatement([]))]),
            [], new BoundBlockStatement([]));
        var outer = new BoundTryStatement(new BoundBlockStatement([new BoundLabeledStatement(first, new BoundBlockStatement([])), inner]),
            [], new BoundBlockStatement([]));
        var stale = new BoundBlockStatement([]);
        var result = Rewrite(new BoundBlockStatement([outer]), new AsyncResumePoint(0, first, []), new AsyncResumePoint(1, second, [stale]));
        var outerEntry = Assert.IsType<BoundLabeledStatement>(Assert.Single(result.Statements));
        Assert.Same(outerEntry.Label, Target(_prologue[1]));
        Assert.Same(outerEntry.Label, Target(_prologue[2]));
        var statements = Assert.IsType<BoundTryStatement>(outerEntry.Statement).TryBlock.Statements.ToArray();
        Assert.Same(first, Target(statements[0]));
        var innerEntry = Assert.IsType<BoundLabeledStatement>(statements.Last());
        Assert.Same(innerEntry.Label, Target(statements[1]));
        var innerBody = Assert.IsType<BoundTryStatement>(innerEntry.Statement).TryBlock;
        Assert.Same(second, Target(innerBody.Statements.First()));
        Assert.Equal(2, innerBody.Statements.Count());
    }
}
