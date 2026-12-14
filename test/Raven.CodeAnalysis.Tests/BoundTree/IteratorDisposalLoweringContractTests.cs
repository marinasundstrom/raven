using System.Collections.Immutable;

using Raven.CodeAnalysis.Tests.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

public sealed class IteratorDisposalLoweringContractTests
{
    [Fact]
    [Trait("Target", "Shared")]
    public void SuspensionsShareOnlyEnclosingFramesAndResolveLateFinallyBodies()
    {
        var machine = Named("Core", "Machine");
        var state = Field("state", Named("Core", "Int32"));
        var unit = Named("Core", "Unit");
        var outer = new IteratorFinallyFrame(null);
        var inner = new IteratorFinallyFrame(outer);
        var first = new BoundDefaultValueExpression(Named("Core", "Boolean"));
        var second = new BoundDefaultValueExpression(first.Type!);
        List<IteratorPendingCleanup> pending = [new(first, inner), new(second, outer)];

        inner.FinallyBlock = new BoundBlockStatement([]);
        outer.FinallyBlock = new BoundBlockStatement([]);
        var body = IteratorDisposalLowering.Build(pending, machine, state, unit);
        var branches = body.Statements.OfType<BoundIfStatement>().ToArray();
        Assert.Equal(2, branches.Length);
        Assert.Same(first, branches[0].Condition);
        Assert.Same(second, branches[1].Condition);
        var nested = Assert.IsType<BoundBlockStatement>(branches[0].ThenNode);
        var protectedCleanup = Assert.Single(nested.Statements.OfType<BoundBlockStatement>());
        var region = Assert.IsType<BoundTryStatement>(Assert.Single(protectedCleanup.Statements));
        Assert.Empty(region.CatchClauses);
        Assert.Same(inner.FinallyBlock, region.TryBlock);
        Assert.Same(outer.FinallyBlock, region.FinallyBlock);
        var remaining = Assert.IsType<BoundBlockStatement>(branches[1].ThenNode);
        Assert.Same(outer.FinallyBlock, Assert.Single(remaining.Statements.OfType<BoundBlockStatement>()));
    }

    [Theory]
    [Trait("Target", "DotNet")]
    [InlineData(true)]
    [InlineData(false)]
    public void DotNetLinkedSourceIsGuardedOnlyWhenDisposable(bool hasDispose)
    {
        var source = Named("Core", "Source");
        var services = new UseDisposalContractTests.Services();
        var method = Make<MethodSymbol>(SymbolKind.Method, "Dispose");
        Set(method, "get_IsStatic", !hasDispose);
        Set(method, "get_Parameters", ImmutableArray<ParameterSymbol>.Empty);
        Set(method, "get_ReturnType", services.Unit);
        Set(services.Unit, "get_IsValueType", true);
        Set(source, "GetMembers", ImmutableArray.Create<Symbol>(method));
        var storage = Field("combined", source);
        var state = Field("state", Named("Core", "Int32"));
        var pending = new BoundBlockStatement([]);
        var body = IteratorDisposalLowering.BuildAsync(services, state, storage, pending);
        var region = Assert.IsType<BoundTryStatement>(body.Statements.First());
        Assert.Empty(region.CatchClauses);
        Assert.Same(pending, region.TryBlock);
        var cleanup = region.FinallyBlock!.Statements;
        var assignment = Assert.IsType<BoundAssignmentStatement>(cleanup.Last());
        Assert.Same(state, Assert.IsType<BoundFieldAssignmentExpression>(assignment.Expression).Field);
        if (!hasDispose)
        {
            Assert.Single(cleanup);
            return;
        }

        var guard = Assert.IsType<BoundIfStatement>(cleanup.First());
        var pattern = Assert.IsType<BoundIsPatternExpression>(guard.Condition);
        Assert.IsType<BoundNotPattern>(pattern.Pattern);
        Assert.Same(storage, Assert.IsType<BoundFieldAccess>(pattern.Expression).Field);
        var call = Assert.IsType<BoundInvocationExpression>(Assert.IsType<BoundExpressionStatement>(guard.ThenNode).Expression);
        Assert.Same(method, call.Method);
        Assert.Same(pattern.Expression, call.Receiver);
    }

    private static FieldSymbol Field(string name, TypeSymbol type)
    {
        var field = Make<FieldSymbol>(SymbolKind.Field, name);
        Set(field, "get_Type", type);
        return field;
    }
}
