using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class StorageAccessLoweringContractTests
{
    private sealed class Visitor : BoundTreeRewriter
    {
        internal List<BoundNode> Visits { get; } = [];

        public override BoundNode? Visit(BoundNode? node)
        {
            if (node is not null)
                Visits.Add(node);
            return node;
        }

        public override BoundExpression? VisitExpression(BoundExpression? node)
            => (BoundExpression?)Visit(node);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void IndexerCapturesPrecedeTheOperationExactlyOnce(bool write)
    {
        var visitor = new Visitor();
        var lowering = new StorageAccessLowering(visitor);
        var type = Named("A", "Example.Value");
        var unit = Named("A", "Example.Unit");
        var indexer = Make<PropertySymbol>(SymbolKind.Property, "Item");
        Set(indexer, "get_Type", type);
        var receiver = new BoundUnitExpression(type);
        var argument = new BoundUnitExpression(type);
        var right = new BoundUnitExpression(type);
        var first = new BoundBlockStatement([]);
        var second = new BoundBlockStatement([]);
        var access = new BoundIndexerAccessExpression(receiver, [argument], indexer, [first, second]);

        var result = write
            ? lowering.RewriteIndexerAssignment(new BoundIndexerAssignmentExpression(access, right, unit))
            : lowering.RewriteIndexer(access);
        var block = Assert.IsType<BoundBlockExpression>(result);
        Assert.Same(block, Assert.Single(visitor.Visits));
        Assert.Same(write ? unit : type, block.Type);
        var statements = block.Statements.ToArray();
        Assert.Equal(3, statements.Length);
        Assert.Same(first, statements[0]);
        Assert.Same(second, statements[1]);
        var tail = Assert.IsType<BoundExpressionStatement>(statements[2]).Expression;
        if (write)
        {
            var assignment = Assert.IsType<BoundIndexerAssignmentExpression>(tail);
            Assert.Same(right, assignment.Right);
            tail = assignment.Left;
        }

        var rewritten = Assert.IsType<BoundIndexerAccessExpression>(tail);
        Assert.Empty(rewritten.Captures);
        Assert.Same(receiver, rewritten.Receiver);
        Assert.Same(argument, Assert.Single(rewritten.Arguments));
        Assert.Same(indexer, rewritten.Indexer);
        Assert.Null(lowering.RewriteIndexer(rewritten));
        Assert.Null(lowering.RewriteIndexerAssignment(new BoundIndexerAssignmentExpression(rewritten, right, unit)));
        Assert.Single(visitor.Visits);
    }

    private static FieldSymbol Field(string name, TypeSymbol type)
    {
        var field = Make<FieldSymbol>(SymbolKind.Field, name);
        Set(field, "get_Type", type);
        return field;
    }

    [Theory]
    [InlineData("member")]
    [InlineData("field")]
    [InlineData("assignment")]
    public void WideTupleUsesTheOrderedStoragePath(string operation)
    {
        var visitor = new Visitor();
        var lowering = new StorageAccessLowering(visitor);
        var type = Named("A", "Example.Tuple");
        var receiver = new BoundUnitExpression(type);
        var right = new BoundUnitExpression(type);
        var outer = Field("Rest", type);
        var inner = Field("Rest", type);
        var item = Field("Item1", type);
        var tuple = new TupleFieldSymbol("alias", item, type, [], storagePath: [outer, inner]);
        const BoundExpressionReason reason = BoundExpressionReason.TypeMismatch;

        BoundExpression? storage;
        switch (operation)
        {
            case "member":
                var member = Assert.IsType<BoundMemberAccessExpression>(lowering.RewriteMember(new BoundMemberAccessExpression(receiver, tuple, reason)));
                Assert.Same(item, member.Member);
                Assert.Equal(reason, member.Reason);
                storage = member.Receiver;
                break;
            case "field":
                var field = Assert.IsType<BoundFieldAccess>(lowering.RewriteField(new BoundFieldAccess(receiver, tuple, reason)));
                Assert.Same(item, field.Field);
                Assert.Equal(reason, field.Reason);
                storage = field.Receiver;
                break;
            default:
                var assignment = Assert.IsType<BoundFieldAssignmentExpression>(lowering.RewriteFieldAssignment(
                    new BoundFieldAssignmentExpression(receiver, tuple, right, type)));
                Assert.Same(item, assignment.Field);
                Assert.Same(right, assignment.Right);
                Assert.True(assignment.RequiresReceiverAddress);
                storage = assignment.Receiver;
                break;
        }

        var nested = Assert.IsType<BoundMemberAccessExpression>(storage);
        Assert.Same(inner, nested.Member);
        var root = Assert.IsType<BoundMemberAccessExpression>(nested.Receiver);
        Assert.Same(outer, root.Member);
        Assert.Same(receiver, root.Receiver);
        Assert.Equal(operation == "assignment" ? new BoundNode[] { receiver, right } : [receiver], visitor.Visits);
    }

    [Fact]
    public void DirectFieldsAndMissingReceiversStayWithTheOrdinaryVisitor()
    {
        var visitor = new Visitor();
        var lowering = new StorageAccessLowering(visitor);
        var type = Named("A", "Example.Tuple");
        var value = new BoundUnitExpression(type);
        var item = Field("Item1", type);
        var direct = new TupleFieldSymbol("alias", item, type, []);
        var nested = new TupleFieldSymbol("nested", item, type, [], storagePath: [Field("Rest", type)]);
        Assert.Null(lowering.RewriteMember(new BoundMemberAccessExpression(value, direct)));
        Assert.Null(lowering.RewriteField(new BoundFieldAccess(value, item)));
        Assert.Null(lowering.RewriteField(new BoundFieldAccess(null, nested)));
        Assert.Null(lowering.RewriteFieldAssignment(new BoundFieldAssignmentExpression(value, direct, value, type)));
        Assert.Empty(visitor.Visits);
    }
}
