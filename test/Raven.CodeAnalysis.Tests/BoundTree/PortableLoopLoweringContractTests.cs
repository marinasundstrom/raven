using System.Collections.Immutable;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class PortableLoopLoweringContractTests
{
    internal sealed class Services : PortableLoopLoweringServices, BinaryOperatorServices
    {
        private readonly Dictionary<SpecialType, NamedTypeSymbol> _types = [];
        internal List<BoundExpression> Inputs { get; } = [];
        internal List<TypeSymbol> Conversions { get; } = [];
        internal List<(BoundStatement Body, LabelSymbol End, LabelSymbol Next)> Bodies { get; } = [];

        public LocalSymbol Temporary(string name, TypeSymbol type, bool mutable)
        {
            var local = Make<LocalSymbol>(SymbolKind.Local, name);
            Set(local, "get_Type", type);
            Set(local, "get_IsMutable", mutable);
            return local;
        }

        public LabelSymbol Label(string name) => Make<LabelSymbol>(SymbolKind.Label, name);

        public BoundExpression Input(BoundExpression expression)
        {
            Inputs.Add(expression);
            return expression;
        }

        public BoundStatement Body(BoundStatement body, LabelSymbol end, LabelSymbol next)
        {
            Bodies.Add((body, end, next));
            return body;
        }

        public BoundExpression ConvertReceiver(BoundExpression receiver, TypeSymbol type)
        {
            Conversions.Add(type);
            return receiver;
        }

        public TypeSymbol ErrorTypeSymbol => throw new NotSupportedException();
        public bool HasRuntimeSelfContract => false;
        public MethodSymbol? ProjectRuntimeSelfOperator(TypeSymbol receiver, MethodSymbol method) => null;
        public TypeSymbol CreateNullableType(TypeSymbol type) => throw new NotSupportedException();
        public Conversion ClassifyConversion(TypeSymbol source, TypeSymbol destination, bool includeUserDefined)
            => new(isIdentity: ReferenceEquals(source, destination));

        public NamedTypeSymbol GetSpecialType(SpecialType specialType)
        {
            if (!_types.TryGetValue(specialType, out var type))
            {
                type = Named("Runtime", specialType.ToString());
                Set(type, "get_SpecialType", specialType);
                Set(type, "get_EnumUnderlyingType", null);
                Set(type, "get_IsValueType", true);
                Set(type, "get_IsReferenceType", false);
                _types.Add(specialType, type);
            }
            return type;
        }
    }

    private sealed class Walker : BoundTreeWalker
    {
        internal List<BoundLiteralExpression> Literals { get; } = [];
        internal List<LocalSymbol> Resources { get; } = [];

        public override void VisitLiteralExpression(BoundLiteralExpression node) => Literals.Add(node);

        public override void VisitLocalDeclarationStatement(BoundLocalDeclarationStatement node)
        {
            if (node.IsUsing)
                Resources.AddRange(node.Declarators.Select(item => item.Local));
            base.VisitLocalDeclarationStatement(node);
        }
    }

    [Theory]
    [InlineData(true, true, 1)]
    [InlineData(true, false, 1)]
    [InlineData(false, true, 1)]
    [InlineData(false, false, 1)]
    [InlineData(true, true, -2)]
    [InlineData(false, true, 2)]
    [InlineData(true, false, 0)]
    public void RangeVisitsOperandsOnceAndPreservesNumericWidth(bool wide, bool exclusive, int increment)
    {
        var services = new Services();
        var type = services.GetSpecialType(wide ? SpecialType.System_Int64 : SpecialType.System_Int32);
        BoundExpression Literal(int n) => new BoundLiteralExpression(BoundLiteralExpressionKind.NumericLiteral, wide ? (object)(long)n : n, type);
        var start = Literal(0);
        var limit = Literal(12);
        var step = Literal(increment);
        var iteration = ForIterationInfo.ForRange(type, start, limit, step, rangeUpperExclusive: exclusive);
        var local = exclusive ? services.Temporary("item", type, false) : null;
        var body = new BoundBlockStatement([]);
        var node = new BoundForStatement(local, iteration, start, body);
        var end = services.Label("end");
        var next = services.Label("next");
        Assert.True(PortableLoopLowering.SupportsRange(node));
        var result = new PortableLoopLowering(services, services).ExpandRange(node, end, next);
        Assert.Equal(new[] { start, limit, step }, services.Inputs);
        Assert.Equal(((BoundStatement)body, end, next), Assert.Single(services.Bodies));
        var walker = new Walker();
        walker.Visit(result);
        Assert.NotEmpty(walker.Literals);
        Assert.All(walker.Literals, literal =>
        {
            Assert.Same(type, literal.Type);
            Assert.IsType(wide ? typeof(long) : typeof(int), literal.Value);
        });
    }

    [Fact]
    public void VectorRequiresRankOneAndVisitsCollectionOnce()
    {
        var services = new Services();
        var type = services.GetSpecialType(SpecialType.System_Int32);
        var array = Make<ArrayTypeSymbol>(SymbolKind.Type, "items", TypeKind.Array);
        Set(array, "get_ElementType", type);
        var length = Make<PropertySymbol>(SymbolKind.Property, "Length");
        Set(length, "get_Type", type);
        Set(array, "GetMembers", ImmutableArray.Create<Symbol>(length));
        var collection = new BoundUnitExpression(array);
        var item = services.Temporary("item", type, false);
        var node = new BoundForStatement(item, ForIterationInfo.ForArray(array), collection, new BoundBlockStatement([]));
        Set(array, "get_Rank", 2);
        Assert.False(PortableLoopLowering.SupportsArray(node));
        Set(array, "get_Rank", 1);
        Assert.True(PortableLoopLowering.SupportsArray(node));
        new PortableLoopLowering(services, services).ExpandArray(node, services.Label("end"), services.Label("next"));
        Assert.Same(collection, Assert.Single(services.Inputs));
        Assert.Same(node.Body, Assert.Single(services.Bodies).Body);
    }

    [Theory]
    [InlineData(false, false)]
    [InlineData(true, true)]
    [InlineData(false, true)]
    [InlineData(true, false)]
    public void EnumerationPreservesReceiverAndCleanupPolicy(bool extension, bool dispose)
    {
        var services = new Services();
        var source = Named("Runtime", "Source");
        var iterator = Named("Runtime", "Iterator");
        Set(iterator, "get_IsReferenceType", true);
        Set(iterator, "get_IsValueType", false);
        var type = services.GetSpecialType(SpecialType.System_Int32);
        var get = Method("GetEnumerator", source, iterator);
        var move = Method("MoveNext", iterator, services.GetSpecialType(SpecialType.System_Boolean));
        var current = Method("Current", iterator, type);
        Set(source, "get_TypeArguments", ImmutableArray.Create<TypeSymbol>(type));
        var iteration = ForIterationInfo.ForGeneric(source, iterator, get, move, current);
        var collection = new BoundUnitExpression(source);
        var node = new BoundForStatement(services.Temporary("item", type, false), iteration, collection, new BoundBlockStatement([]));
        foreach (var method in new[] { move, current })
        {
            Set(method, "get_IsStatic", true);
            Assert.False(PortableLoopLowering.SupportsEnumeration(node));
            Set(method, "get_IsStatic", false);
        }
        if (extension)
        {
            Set(get, "get_IsStatic", true);
            Set(get, "get_IsExtensionMethod", true);
            Assert.False(PortableLoopLowering.SupportsEnumeration(node));
            var receiver = Make<ParameterSymbol>(SymbolKind.Parameter, "source");
            Set(receiver, "get_Type", source);
            Set(get, "get_Parameters", ImmutableArray.Create(receiver));
        }

        Assert.True(PortableLoopLowering.SupportsEnumeration(node));
        var result = new PortableLoopLowering(services, services).ExpandEnumeration(node, services.Label("end"), services.Label("next"), dispose);
        Assert.Same(collection, Assert.Single(services.Inputs));
        Assert.Equal(new TypeSymbol[] { source, iterator, iterator }, services.Conversions);
        Assert.Same(node.Body, Assert.Single(services.Bodies).Body);
        var walker = new Walker();
        walker.Visit(result);
        if (dispose)
            Assert.Same(iterator, Assert.Single(walker.Resources).Type);
        else
            Assert.Empty(walker.Resources);
    }

    internal static MethodSymbol Method(string name, NamedTypeSymbol owner, TypeSymbol result)
    {
        var method = Make<MethodSymbol>(SymbolKind.Method, name);
        Set(method, "get_ContainingType", owner);
        Set(method, "get_ReturnType", result);
        Set(method, "get_IsStatic", false);
        Set(method, "get_Parameters", ImmutableArray<ParameterSymbol>.Empty);
        Set(method, "GetReturnTypeAttributes", ImmutableArray<AttributeData>.Empty);
        return method;
    }
}
