using System.Collections.Immutable;

using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class ObjectCreationLoweringContractTests
{
    private sealed class Context : BoundTreeRewriter, ObjectCreationLoweringServices, BinaryOperatorServices
    {
        public NamedTypeSymbol Owner { get; } = Named("A", "Example.Widget");
        public TypeSymbol UnitType { get; } = Make<NamedTypeSymbol>(SymbolKind.Type, "Unit", TypeKind.Struct);
        public TypeSymbol ErrorTypeSymbol { get; } = Make<NamedTypeSymbol>(SymbolKind.Type, "Error", TypeKind.Error);
        public bool HasRuntimeSelfContract => false;
        public MethodSymbol? ProjectRuntimeSelfOperator(TypeSymbol receiver, MethodSymbol method) => null;
        public TypeSymbol CreateNullableType(TypeSymbol type) => throw new NotSupportedException();
        public Conversion ClassifyConversion(TypeSymbol source, TypeSymbol destination, bool includeUserDefined)
            => ReferenceEquals(source, destination) ? new Conversion(isIdentity: true) : Conversion.None;

        public BoundBlockExpression? VisitedBlock { get; private set; }

        public override BoundNode? VisitBlockExpression(BoundBlockExpression node) =>
            VisitedBlock = (BoundBlockExpression)base.VisitBlockExpression(node)!;

        public NamedTypeSymbol GetSpecialType(SpecialType specialType) => throw new NotSupportedException();
        public BoundExpression ConvertValue(BoundExpression value, TypeSymbol type) => value;
        public ObjectCreationLowering Lowering => new(this, this, this);

        public LocalSymbol Temporary(string name, TypeSymbol type, bool mutable)
        {
            Assert.NotEqual(TypeKind.Null, type.TypeKind);
            var local = Make<LocalSymbol>(SymbolKind.Local, name);
            Set(local, "get_Type", type);
            Set(local, "get_IsMutable", mutable);
            return local;
        }

        public MethodSymbol Method(string name)
        {
            var method = Make<MethodSymbol>(SymbolKind.Method, name);
            Set(method, "get_ContainingType", Owner);
            Set(method, "get_IsStatic", false);
            Set(method, "get_ReturnType", UnitType);
            Set(UnitType, "get_IsValueType", true);
            Set(UnitType, "get_BaseType", null);
            Set(method, "GetReturnTypeAttributes", ImmutableArray<AttributeData>.Empty);
            return method;
        }
    }

    [Fact]
    public void ConstructorArgumentEvaluationNeverRequiresStorageOfTheNullLiteralType()
    {
        var context = new Context();
        var nullType = Make<TypeSymbol>(SymbolKind.Type, "null", TypeKind.Null);
        var argument = new BoundBlockExpression([], context.UnitType);
        var omitted = new BoundLiteralExpression(BoundLiteralExpressionKind.NullLiteral, null, nullType);
        var node = new BoundObjectCreationExpression(context.Method(".ctor"), [argument, omitted]);

        context.Lowering.Lower(node);

        Assert.NotNull(context.VisitedBlock);
    }

    [Fact]
    public void OrdinaryArgumentsAreRewrittenOnceEvenWhenReadRepeatedly()
    {
        var context = new Context();
        var value = new BoundUnitExpression(context.UnitType);
        var count = 0;
        IEnumerable<BoundExpression> Inputs()
        {
            count++;
            yield return value;
        }

        var node = new BoundObjectCreationExpression(context.Method(".ctor"), Inputs());
        var result = Assert.IsType<BoundObjectCreationExpression>(context.Lowering.Lower(node));
        Assert.Same(value, Assert.Single(result.Arguments));
        Assert.Same(value, Assert.Single(result.Arguments));
        Assert.Equal(1, count);
    }

    [Fact]
    public void CompoundInitializerUsesBoundResultAndPreservesSourceOperand()
    {
        var context = new Context();
        var field = Make<FieldSymbol>(SymbolKind.Field, "Value");
        Set(field, "get_Type", context.UnitType);
        var marker = new BoundTypeExpression(context.Owner);
        var operand = new BoundUnitExpression(context.UnitType);
        var result = new BoundConversionExpression(operand, context.UnitType, new Conversion(isIdentity: true));
        var store = new BoundFieldAssignmentExpression(marker, field, result, context.UnitType);
        var entry = new BoundObjectInitializerAssignmentEntry(field, SyntaxKind.PlusEqualsToken, operand,
            new InitializerOperation(marker, operand, store));
        var node = new BoundObjectCreationExpression(context.Method(".ctor"), [],
            initializer: new BoundObjectInitializer([entry]));
        var block = Assert.IsType<BoundBlockExpression>(context.Lowering.Lower(node));
        var assignment = Assert.IsType<BoundFieldAssignmentExpression>(Effect(block.Statements.ElementAt(1)));
        Assert.Same(Effect(block.Statements.Last()), assignment.Receiver);
        Assert.Same(operand, entry.Value);
        Assert.Same(operand, Assert.IsType<BoundConversionExpression>(assignment.Right).Expression);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void BlockArgumentsPreserveOrderedEntriesOnTheSameInstance(bool directLocal)
    {
        var context = new Context();
        var receiver = new BoundUnitExpression(context.UnitType);
        var block = new BoundBlockExpression([], context.UnitType);
        var property = Make<PropertySymbol>(SymbolKind.Property, "First");
        var field = Make<FieldSymbol>(SymbolKind.Field, "Second");
        Set(property, "get_Type", context.UnitType);
        Set(field, "get_Type", context.UnitType);
        var first = new BoundUnitExpression(context.UnitType);
        var second = new BoundUnitExpression(context.UnitType);
        var initializer = new BoundObjectInitializer([
            new BoundObjectInitializerAssignmentEntry(property, first),
            new BoundObjectInitializerAssignmentEntry(field, second)]);
        var node = new BoundObjectCreationExpression(context.Method(".ctor"), [block], receiver, initializer);
        var local = context.Temporary("result", context.Owner, false);
        var statements = new List<BoundStatement>();
        if (directLocal)
        {
            var declaration = new BoundLocalDeclarationStatement([new BoundVariableDeclarator(local, node)]);
            Assert.True(context.Lowering.TryAppendLocal(declaration, statements));
        }
        else
        {
            statements.AddRange(Assert.IsType<BoundBlockExpression>(context.Lowering.Lower(node)).Statements);
        }

        Assert.Equal(directLocal ? 5 : 6, statements.Count);
        var stores = statements.Take(3).Cast<BoundLocalDeclarationStatement>().Select(s => s.Declarators.Single()).ToArray();
        Assert.Same(receiver, stores[0].Initializer);
        Assert.NotNull(context.VisitedBlock);
        Assert.Same(context.VisitedBlock, stores[1].Initializer);
        var creation = Assert.IsType<BoundObjectCreationExpression>(stores[2].Initializer);
        Assert.Null(creation.Initializer);
        Assert.Same(stores[0].Local, Assert.IsType<BoundLocalAccess>(creation.Receiver).Local);
        Assert.Same(stores[1].Local, Assert.IsType<BoundLocalAccess>(Assert.Single(creation.Arguments)).Local);
        var set = Assert.IsType<BoundPropertyAssignmentExpression>(Effect(statements[3]));
        var write = Assert.IsType<BoundFieldAssignmentExpression>(Effect(statements[4]));
        Assert.Same(first, set.Right);
        Assert.Same(second, write.Right);
        Assert.Same(set.Receiver, write.Receiver);
        Assert.Same(stores[2].Local, Assert.IsType<BoundLocalAccess>(set.Receiver).Local);
        if (directLocal)
            Assert.Same(local, stores[2].Local);
        else
            Assert.Same(set.Receiver, Effect(statements[5]));
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void ContentRequiresCompatibleInstanceAdd(bool compatible)
    {
        var context = new Context();
        var value = new BoundUnitExpression(context.UnitType);
        var add = context.Method("Add");
        var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, "item");
        Set(parameter, "get_Type", compatible ? context.UnitType : context.Owner);
        Set(add, "get_Parameters", ImmutableArray.Create(parameter));
        Set(context.Owner, "GetMembers", ImmutableArray.Create<Symbol>(add));
        var node = new BoundObjectCreationExpression(context.Method(".ctor"), [],
            initializer: new BoundObjectInitializer([new BoundObjectInitializerExpressionEntry(value)]));
        var result = Assert.IsType<BoundBlockExpression>(context.Lowering.Lower(node));
        var effect = Effect(result.Statements.ElementAt(1));
        if (compatible)
        {
            var call = Assert.IsType<BoundInvocationExpression>(effect);
            Assert.Same(add, call.Method);
            Assert.Same(value, Assert.Single(call.Arguments));
            Assert.Same(call.Receiver, Effect(result.Statements.Last()));
        }
        else
        {
            Assert.Equal(BoundExpressionReason.TypeMismatch, Assert.IsType<BoundErrorExpression>(effect).Reason);
        }
    }

    [Theory]
    [InlineData(SyntaxKind.PlusEqualsToken)]
    [InlineData(SyntaxKind.MinusEqualsToken)]
    public void EventUsesSelectedAccessor(SyntaxKind kind)
    {
        var context = new Context();
        var value = new BoundUnitExpression(context.UnitType);
        var evt = Make<EventSymbol>(SymbolKind.Event, "Changed");
        var accessor = context.Method("Accessor");
        Set(evt, "get_Type", context.UnitType);
        Set(evt, kind == SyntaxKind.PlusEqualsToken ? "get_AddMethod" : "get_RemoveMethod", accessor);
        var node = new BoundObjectCreationExpression(context.Method(".ctor"), [],
            initializer: new BoundObjectInitializer([new BoundObjectInitializerAssignmentEntry(evt, kind, value)]));
        var result = Assert.IsType<BoundBlockExpression>(context.Lowering.Lower(node));
        var call = Assert.IsType<BoundInvocationExpression>(Effect(result.Statements.ElementAt(1)));
        Assert.Same(accessor, call.Method);
        Assert.Same(value, Assert.Single(call.Arguments));
    }

    private static BoundExpression Effect(BoundStatement statement) => Assert.IsType<BoundExpressionStatement>(statement).Expression;
}
