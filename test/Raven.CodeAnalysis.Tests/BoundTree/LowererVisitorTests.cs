using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class LowererVisitorTests
{
    private sealed class Types : BoundNodeTypeProvider
    {
        public NamedTypeSymbol UnitTypeSymbol { get; } = Named("Core", "Unit");
        public TypeSymbol NullTypeSymbol { get; } = Make<TypeSymbol>(SymbolKind.Type, "null", TypeKind.Null);
        public TypeSymbol ErrorTypeSymbol { get; } = Named("Core", "Error");
    }

    private readonly Types _types = new();
    private readonly MethodSymbol _owner = Make<MethodSymbol>(SymbolKind.Method, "Owner");

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void IndexerVisitsCapturesOnceBeforeReadOrWrite(bool write)
    {
        var visitor = new Lowerer(_owner, _types, null);
        var type = Named("App", "Value");
        var indexer = Make<PropertySymbol>(SymbolKind.Property, "Item");
        Set(indexer, "get_Type", type);
        var receiver = new BoundDefaultValueExpression(type);
        var capture = new BoundUnitExpression(_types.UnitTypeSymbol);
        var access = new BoundIndexerAccessExpression(receiver, [], indexer, [new BoundExpressionStatement(capture)]);
        BoundExpression input = write
            ? new BoundIndexerAssignmentExpression(access, receiver, _types.UnitTypeSymbol)
            : access;

        var result = Assert.IsType<BoundBlockExpression>(visitor.VisitExpression(input));
        var statements = result.Statements.ToArray();
        Assert.Equal(2, statements.Length);
        Assert.Same(capture, Assert.IsType<BoundExpressionStatement>(statements[0]).Expression);
        var tail = Assert.IsType<BoundExpressionStatement>(statements[1]).Expression;
        if (write)
            tail = Assert.IsType<BoundIndexerAssignmentExpression>(tail).Left;
        var rewritten = Assert.IsType<BoundIndexerAccessExpression>(tail);
        Assert.Same(indexer, rewritten.Indexer);
        Assert.Empty(rewritten.Captures);
    }

    [Fact]
    public void DictionaryVisitsNestedCallWithHostUnitType()
    {
        var visitor = new Lowerer(_owner, _types, null);
        var method = Make<MethodSymbol>(SymbolKind.Method, "Omitted");
        var type = Named("App", "Value");
        Set(type, "get_IsValueType", true);
        Set(type, "get_BaseType", null);
        Set(method, "get_ReturnType", type);
        Set(method, "GetReturnTypeAttributes", ImmutableArray<AttributeData>.Empty);
        var call = new BoundInvocationExpression(method, [], null, null, false, true);
        var key = new BoundDefaultValueExpression(type);
        var input = new BoundDictionaryExpression(Named("App", "Map"), [new DictionaryEntryBinding(key, call)]);

        var result = Assert.IsType<BoundDictionaryExpression>(visitor.VisitExpression(input));
        var entry = Assert.IsType<DictionaryEntryBinding>(Assert.Single(result.Elements));
        Assert.Same(key, entry.Key);
        Assert.Same(_types.UnitTypeSymbol, Assert.IsType<BoundUnitExpression>(entry.Value).Type);
        Assert.Same(result, visitor.VisitExpression(result));
    }

    [Fact]
    public void NullDiscardUsesHostNullType()
    {
        var visitor = new Lowerer(_owner, _types, null);
        var type = Make<TypeSymbol>(SymbolKind.Type, "null", TypeKind.Null);
        Set(_types.UnitTypeSymbol, "get_IsUnion", false);
        Set(_types.UnitTypeSymbol, "get_IsUnionCase", false);
        var pattern = new BoundDeclarationPattern(type, new BoundDiscardDesignator(type));
        var input = new BoundIsPatternExpression(new BoundUnitExpression(_types.UnitTypeSymbol),
            pattern, Named("Core", "Boolean"), BoundExpressionReason.None);
        var result = Assert.IsType<BoundIsPatternExpression>(visitor.VisitExpression(input));
        var constant = Assert.IsType<BoundConstantPattern>(result.Pattern);
        Assert.Null(constant.ConstantValue);
        Assert.Same(_types.NullTypeSymbol, constant.Type);
    }

    [Fact]
    public void InvocationTemporariesBelongToOwnerAndAreUniqueAcrossVisitors()
    {
        var trace = new LoweringTraceLog();
        InvocationLoweringServices first = new Lowerer(_owner, _types, trace);
        InvocationLoweringServices second = new Lowerer(_owner, _types, null);
        Assert.Same(trace, first.Trace);
        Assert.Null(second.Trace);
        Assert.Same(_owner, first.Owner);
        Assert.Same(_types.ErrorTypeSymbol, first.ErrorType);
        var type = Named("App", "Value");
        var local = first.Temporary("arg", type);
        Assert.Same(_owner, local.ContainingSymbol);
        Assert.Same(type, local.Type);
        Assert.False(local.IsMutable);
        Assert.NotEqual(local.Name, first.Temporary("arg", type).Name);
        Assert.NotEqual(local.Name, second.Temporary("arg", type).Name);
    }
}
