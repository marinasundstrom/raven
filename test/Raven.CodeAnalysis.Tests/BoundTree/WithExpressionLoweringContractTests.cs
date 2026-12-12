using System.Collections.Immutable;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class WithExpressionLoweringContractTests
{
    private sealed class Context : BoundTreeRewriter, ObjectCreationLoweringServices
    {
        public TypeSymbol UnitType { get; } = Make<TypeSymbol>(SymbolKind.Type, "Unit", TypeKind.Struct);
        public NamedTypeSymbol Owner { get; } = Named("A", "Example.Item");
        public List<BoundExpression> Visits { get; } = [];
        public List<BoundExpression> Conversions { get; } = [];

        public override BoundExpression? VisitExpression(BoundExpression? node)
        {
            if (node is not null)
                Visits.Add(node);
            return node;
        }

        public LocalSymbol Temporary(string name, TypeSymbol type, bool mutable)
        {
            var local = Make<LocalSymbol>(SymbolKind.Local, name);
            Set(local, "get_Type", type);
            Set(local, "get_IsMutable", mutable);
            return local;
        }

        public BoundExpression ConvertValue(BoundExpression value, TypeSymbol type)
        {
            Conversions.Add(value);
            return value;
        }

        public FieldSymbol Field(string name)
        {
            var field = Make<FieldSymbol>(SymbolKind.Field, name);
            Set(field, "get_Type", UnitType);
            Set(field, "get_IsStatic", false);
            Set(field, "get_IsConst", false);
            return field;
        }

        public MethodSymbol Method(string name, int count = 0)
        {
            var method = Make<MethodSymbol>(SymbolKind.Method, name);
            Set(method, "get_ContainingType", Owner);
            Set(method, "get_ReturnType", Owner);
            Set(method, "GetReturnTypeAttributes", ImmutableArray<AttributeData>.Empty);
            var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, "value");
            Set(parameter, "get_Type", UnitType);
            Set(method, "get_Parameters", Enumerable.Repeat(parameter, count).ToImmutableArray());
            return method;
        }

        public BoundStatement[] Lower(BoundWithExpression node)
        {
            Set(Owner, "get_IsValueType", false);
            Set(Owner, "get_IsReferenceType", true);
            Set(Owner, "get_BaseType", null);
            var result = new WithExpressionLowering(this, this, UnitType).Lower(node);
            return Assert.IsType<BoundBlockExpression>(result).Statements.ToArray();
        }
    }

    private static BoundExpression Effect(BoundStatement statement) => Assert.IsType<BoundExpressionStatement>(statement).Expression;

    private static BoundVariableDeclarator Store(BoundStatement statement) =>
        Assert.Single(Assert.IsType<BoundLocalDeclarationStatement>(statement).Declarators);

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void ConventionVisitsOnceInSourceOrderAndPassesParametersInSignatureOrder(bool update)
    {
        var context = new Context();
        var receiver = new BoundUnitExpression(context.Owner);
        var first = new BoundUnitExpression(context.UnitType);
        var second = new BoundUnitExpression(context.UnitType);
        var x = context.Field("X");
        var y = context.Field("Y");
        var keep = context.Field("Keep");
        var method = context.Method(update ? "Update" : "With", 3);
        var node = new BoundWithExpression(receiver, [new(y, first), new(x, second)],
            update ? BoundWithStrategyKind.UpdateMethod : BoundWithStrategyKind.WithMethod,
            method, [], [x, keep, y], null, null, context.Owner);
        var statements = context.Lower(node);
        Assert.Equal<BoundExpression>([receiver, first, second], context.Visits);
        var call = Assert.IsType<BoundInvocationExpression>(Effect(statements.Last()));
        Assert.Same(method, call.Method);
        var arguments = call.Arguments.ToArray();
        Assert.Same(Store(statements[2]).Local, Assert.IsType<BoundLocalAccess>(arguments[0]).Local);
        var unchanged = Assert.IsType<BoundMemberAccessExpression>(arguments[1]);
        Assert.Same(keep, unchanged.Member);
        Assert.Same(call.Receiver, unchanged.Receiver);
        Assert.Same(Store(statements[1]).Local, Assert.IsType<BoundLocalAccess>(arguments[2]).Local);
        Assert.Equal(arguments, context.Conversions);
    }

    [Fact]
    public void MemberMethodsChainThePreviousResult()
    {
        var context = new Context();
        var receiver = new BoundUnitExpression(context.Owner);
        var first = new BoundUnitExpression(context.UnitType);
        var second = new BoundUnitExpression(context.UnitType);
        var x = context.Method("WithX", 1);
        var y = context.Method("WithY", 1);
        var node = new BoundWithExpression(receiver, [new(context.Field("X"), first), new(context.Field("Y"), second)],
            BoundWithStrategyKind.WithMemberMethods, null, [x, y], [], null, null, context.Owner);
        var statements = context.Lower(node);
        var outer = Assert.IsType<BoundInvocationExpression>(Effect(statements.Last()));
        var inner = Assert.IsType<BoundInvocationExpression>(outer.Receiver);
        Assert.Same(x, inner.Method);
        Assert.Same(y, outer.Method);
        Assert.Same(first, Assert.Single(inner.Arguments));
        Assert.Same(second, Assert.Single(outer.Arguments));
        Assert.Equal<BoundExpression>([receiver, first, second], context.Visits);
    }

    [Theory]
    [InlineData(true, true)]
    [InlineData(false, true)]
    [InlineData(true, false)]
    [InlineData(false, false)]
    public void ReferenceCopiesWriteOnlyToTheCopy(bool record, bool constructor)
    {
        var context = new Context();
        var receiver = new BoundUnitExpression(context.Owner);
        var property = Make<PropertySymbol>(SymbolKind.Property, "X");
        Set(property, "get_Type", context.UnitType);
        var value = new BoundUnitExpression(context.UnitType);
        var method = context.Method(constructor ? ".ctor" : "Clone");
        var node = new BoundWithExpression(receiver, [new(property, value)],
            record ? BoundWithStrategyKind.RecordClone : BoundWithStrategyKind.Clone,
            null, [], [], constructor ? null : method, constructor ? method : null, context.Owner);
        var statements = context.Lower(node);
        var original = Store(statements[0]);
        var clone = Store(statements[1]);
        Assert.NotSame(original.Local, clone.Local);
        var input = constructor
            ? Assert.Single(Assert.IsType<BoundObjectCreationExpression>(clone.Initializer).Arguments)
            : Assert.IsType<BoundInvocationExpression>(clone.Initializer).Receiver;
        Assert.Same(original.Local, Assert.IsType<BoundLocalAccess>(input).Local);
        Assert.Equal(record ? 2 : 1, context.Conversions.Count);
        var write = Assert.IsType<BoundPropertyAssignmentExpression>(Effect(statements[2]));
        Assert.Same(value, write.Right);
        Assert.Same(Effect(statements.Last()), write.Receiver);
        Assert.Same(clone.Local, Assert.IsType<BoundLocalAccess>(write.Receiver).Local);
    }

    [Fact]
    public void ValueReceiverIsCopiedOnceAndIgnoresUserCopyMethods()
    {
        var context = new Context();
        Set(context.UnitType, "get_IsValueType", true);
        var receiver = new BoundUnitExpression(context.UnitType);
        var value = new BoundUnitExpression(context.UnitType);
        var node = new BoundWithExpression(receiver, [new(context.Field("X"), value)],
            BoundWithStrategyKind.Clone, null, [], [], context.Method("Clone"), context.Method(".ctor"), context.UnitType);
        var statements = context.Lower(node);
        var copy = Store(Assert.Single(statements.OfType<BoundLocalDeclarationStatement>()));
        Assert.Same(receiver, copy.Initializer);
        var write = Assert.IsType<BoundFieldAssignmentExpression>(Effect(statements[1]));
        Assert.Same(copy.Local, Assert.IsType<BoundLocalAccess>(write.Receiver).Local);
        Assert.Same(write.Receiver, Effect(statements.Last()));
    }

    [Fact]
    public void FailedMethodSelectionPreservesTheBindingError()
    {
        var context = new Context();
        var node = new BoundWithExpression(new BoundUnitExpression(context.Owner), [],
            BoundWithStrategyKind.UpdateMethod, null, [], [], null, null, context.Owner, BoundExpressionReason.Ambiguous);
        var result = new WithExpressionLowering(context, context, context.UnitType).Lower(node);
        Assert.Equal(BoundExpressionReason.Ambiguous, Assert.IsType<BoundErrorExpression>(result).Reason);
        Assert.Empty(context.Visits);
    }
}
