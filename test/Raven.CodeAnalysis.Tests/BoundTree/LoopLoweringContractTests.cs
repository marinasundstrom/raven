using System.Collections.Immutable;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class LoopLoweringContractTests
{
    private static LabelSymbol Label(string name)
    {
        var label = Make<LabelSymbol>(SymbolKind.Label, name);
        Set(label, "get_Locations", ImmutableArray<Location>.Empty);
        Set(label, "get_DeclaringSyntaxReferences", ImmutableArray<SyntaxReference>.Empty);
        return label;
    }

    private sealed class Visitor : BoundTreeRewriter, LoopLoweringServices
    {
        internal Visitor() => Loops = new LoopLowering(this, this);

        internal LoopLowering Loops { get; }
        internal bool Expand { get; init; }
        internal Action<BoundStatement>? OnBody { get; set; }
        internal List<LabelSymbol> Labels { get; } = [];
        internal int Conditions { get; private set; }

        public LabelSymbol CreateLoopLabel(string prefix)
        {
            var label = Label(prefix);
            Labels.Add(label);
            return label;
        }

        public bool CanExpand(BoundForStatement node) => Expand;

        public BoundStatement ExpandFor(BoundForStatement node, LabelSymbol end, LabelSymbol next)
            => Loops.VisitBody(node.Body, end, next);

        public BoundStatement VisitRetainedFor(BoundForStatement node) => VisitStatement(node.Body);

        public override BoundStatement VisitStatement(BoundStatement statement)
        {
            OnBody?.Invoke(statement);
            return statement;
        }

        public override BoundExpression? VisitExpression(BoundExpression? node)
        {
            Conditions++;
            return node;
        }
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void ChainedLabelsResolveAcrossNestedRetainedLoops(bool isWhile)
    {
        var visitor = new Visitor();
        var loops = visitor.Loops;
        var first = Label("first");
        var alias = Label("alias");
        var missing = Label("other");
        var type = Named("A", "Example.Value");
        var value = new BoundUnitExpression(type);
        var inner = new BoundBlockStatement([]);
        var retained = new BoundForStatement(null, ForIterationInfo.ForNonGeneric(type), value, inner);
        BoundStatement outer = isWhile ? new BoundWhileStatement(value, retained) : new BoundLoopStatement(retained);
        var labeled = new BoundLabeledStatement(first, new BoundLabeledStatement(alias, outer));
        var visits = 0;
        visitor.OnBody = body =>
        {
            visits++;
            if (ReferenceEquals(body, retained))
            {
                Assert.Same(visitor.Labels[0], loops.Transfer(null, false)!.Target);
                loops.RewriteFor(retained);
                Assert.Same(visitor.Labels[1], loops.Transfer(null, true)!.Target);
                return;
            }

            Assert.Same(inner, body);
            Assert.Null(loops.Transfer(null, false));
            var next = loops.TransferExpression(null, true, type);
            Assert.Null(Assert.IsType<BoundContinueStatement>(Assert.Single(next.Statements)).TargetLabel);
            var exit = loops.TransferExpression(missing, false, type);
            Assert.Same(missing, Assert.IsType<BoundBreakStatement>(Assert.Single(exit.Statements)).TargetLabel);
            Assert.Null(loops.Transfer(missing, true));
            Assert.Same(visitor.Labels[0], loops.Transfer(first, false)!.Target);
            Assert.Same(visitor.Labels[1], loops.Transfer(alias, true)!.Target);
            var expression = loops.TransferExpression(first, true, type);
            Assert.Same(type, expression.Type);
            Assert.Same(visitor.Labels[1], Assert.IsType<BoundGotoStatement>(Assert.Single(expression.Statements)).Target);
        };

        Assert.Null(loops.RewriteLabeled(labeled, forOnly: true));
        Assert.Empty(visitor.Labels);
        var result = Assert.IsType<BoundLabeledStatement>(loops.RewriteLabeled(labeled, forOnly: false));
        Assert.Same(first, result.Label);
        Assert.Same(alias, Assert.IsType<BoundLabeledStatement>(result.Statement).Label);
        Assert.Equal(2, visits);
        Assert.Equal(isWhile ? 1 : 0, visitor.Conditions);
        Assert.Null(loops.Transfer(first, false));
        Assert.Null(loops.Transfer(alias, true));
        Assert.Null(loops.Transfer(null, true));
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void FailedVisitRestoresTheEnclosingTargets(bool retained)
    {
        var visitor = new Visitor();
        var loops = visitor.Loops;
        var outer = new BoundBlockStatement([]);
        var inner = new BoundBlockStatement([]);
        var start = Label("start");
        var end = Label("end");
        var next = Label("next");
        var type = Named("A", "Example.Value");
        visitor.OnBody = body =>
        {
            if (ReferenceEquals(body, inner))
                throw new InvalidOperationException("stop");

            Assert.Throws<InvalidOperationException>(() =>
            {
                if (retained)
                    loops.RewriteFor(new BoundForStatement(null, ForIterationInfo.ForNonGeneric(type), new BoundUnitExpression(type), inner));
                else
                    loops.RewriteLabeled(new BoundLabeledStatement(start, new BoundLoopStatement(inner)), forOnly: false);
            });
            Assert.Null(loops.Transfer(start, true));
            Assert.Same(end, loops.Transfer(null, false)!.Target);
            Assert.Same(next, loops.Transfer(null, true)!.Target);
        };
        loops.VisitBody(outer, end, next);
        Assert.Null(loops.Transfer(null, false));
    }

    [Theory]
    [InlineData((int)ForIterationKind.Array, "for")]
    [InlineData((int)ForIterationKind.Generic, "iterator")]
    [InlineData((int)ForIterationKind.Range, "range")]
    public void ExpandedLoopBindsOnlyItsOwnBody(int kind, string prefix)
    {
        var visitor = new Visitor { Expand = true };
        var type = Named("A", "Example.Value");
        var body = new BoundBlockStatement([]);
        var node = new BoundForStatement(null, new ForIterationInfo((ForIterationKind)kind, type), new BoundUnitExpression(type), body);
        var label = Label("outer");
        var visits = 0;
        visitor.OnBody = statement =>
        {
            Assert.Same(body, statement);
            var target = visitor.Loops.Transfer(null, false)!;
            Assert.StartsWith(prefix, target.Target.Name);
            Assert.Same(visitor.Labels[visits * 2], target.Target);
            Assert.Same(visitor.Labels[visits * 2 + 1], visitor.Loops.Transfer(null, true)!.Target);
            if (visits++ == 1)
                Assert.Same(target.Target, visitor.Loops.Transfer(label, false)!.Target);
        };
        visitor.Loops.RewriteFor(node);
        visitor.Loops.RewriteLabeled(new BoundLabeledStatement(label, node), forOnly: true);
        Assert.Equal(2, visits);
        Assert.Null(visitor.Loops.Transfer(label, false));
        Assert.Null(visitor.Loops.Transfer(null, true));
    }
}
