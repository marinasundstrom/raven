using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

internal sealed class LowererTestContext : LoweringContext
{
    public BinaryOperatorServices Operators { get; } = new PortableLoopLoweringContractTests.Services();
    public bool HasIterationContract => false;
    public bool HasPropagationContract => false;
    public bool SupportsMixedResultAccess => false;
    public ILoweringTraceSink? LoweringTrace => null;
    public RuntimeDisposalContract? DisposalContract { get; init; }
    public NamedTypeSymbol UnitTypeSymbol => GetSpecialType(SpecialType.System_Unit);
    public TypeSymbol NullTypeSymbol { get; } = Make<TypeSymbol>(SymbolKind.Type, "null", TypeKind.Null);
    public TypeSymbol ErrorTypeSymbol { get; } = Named("Core", "Error");
    public NamedTypeSymbol? GetDisposalType(string metadataName, string? assemblyName = null) => null;
    public NamedTypeSymbol GetSpecialType(SpecialType specialType) => Operators.GetSpecialType(specialType);
    public Targets.LockMethods? GetLockMethods() => null;
    public NamedTypeSymbol? MatchFailureType { get; init; }
    public NamedTypeSymbol? ExpressionFactoryType => throw new NotSupportedException();
    public NamedTypeSymbol? ExpressionParameterType => throw new NotSupportedException();
    public TypeSymbol CreateArrayTypeSymbol(TypeSymbol elementType, int rank, int? fixedLength) => throw new NotSupportedException();
}

[Trait("Target", "Shared")]
public sealed class LowererVisitorTests
{
    private readonly LowererTestContext _types = new();
    private readonly MethodSymbol _owner = Make<MethodSymbol>(SymbolKind.Method, "Owner");

    public LowererVisitorTests() => Set(_owner, "get_IsAsync", false);

    [Theory]
    [InlineData(true, true)]
    [InlineData(true, false)]
    [InlineData(false, true)]
    [InlineData(false, false)]
    public void GuardedMatchPreservesFailureContract(bool expression, bool hasConstructor)
    {
        var failureType = Named("Core", "InvalidOperationException");
        var initializer = Make<MethodSymbol>(SymbolKind.Method, ".cctor");
        Set(initializer, "get_IsStatic", true);
        var constructor = Make<MethodSymbol>(SymbolKind.Method, ".ctor");
        Set(constructor, "get_IsStatic", false);
        Set(constructor, "get_Parameters", ImmutableArray<ParameterSymbol>.Empty);
        Set(constructor, "get_ContainingType", failureType);
        ImmutableArray<MethodSymbol> constructors = hasConstructor ? [initializer, constructor] : [initializer];
        Set(failureType, "get_Constructors", constructors);
        var context = new LowererTestContext { MatchFailureType = failureType };
        var visitor = new Lowerer(_owner, context, null);
        var type = context.GetSpecialType(SpecialType.System_Boolean);
        var input = new BoundDefaultValueExpression(type);
        var arm = new BoundMatchArm(new BoundDiscardPattern(type), input, input);
        var statements = expression
            ? Assert.IsType<BoundBlockExpression>(visitor.VisitExpression(new BoundMatchExpression(input, [arm], type))).Statements
            : Assert.IsType<BoundBlockStatement>(visitor.VisitStatement(new BoundMatchStatement(input, [arm]))).Statements;

        var failure = Assert.Single(statements.OfType<BoundThrowStatement>());
        Assert.Equal("Non-exhaustive match", failure.CompilerFailure);
        if (hasConstructor)
            Assert.Same(constructor, Assert.IsType<BoundObjectCreationExpression>(failure.Expression).Constructor);
        else
            Assert.Same(context.GetSpecialType(SpecialType.System_Exception),
                Assert.IsType<BoundDefaultValueExpression>(failure.Expression).Type);
    }

    [Fact]
    public void ObjectConversionSkipsExpressionTreeFactories()
    {
        ConversionLoweringServices visitor = new Lowerer(_owner, _types, null);
        var target = Named("Core", "System.Object");
        Set(target, "get_Arity", 0);
        var callback = Make<NamedTypeSymbol>(SymbolKind.Type, "Callback", TypeKind.Delegate);
        var result = _types.UnitTypeSymbol;
        var lambda = new BoundFunctionExpression([], result, new BoundUnitExpression(result), _owner, callback, [], []);
        var conversion = new BoundConversionExpression(lambda, target, new Conversion(isReference: true));

        Assert.Null(visitor.TryRewriteExpressionTree(conversion, lambda));
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void BlockRoutesPinnedCleanupAccordingToRuntimeContract(bool exceptionHandling)
    {
        var context = new LowererTestContext
        {
            DisposalContract = new RuntimeDisposalContract("Core", "IDisposable", exceptionHandling)
        };
        var local = Make<LocalSymbol>(SymbolKind.Local, "pin");
        var type = Named("Core", "System.Object");
        Set(type, "get_SpecialType", SpecialType.System_Object);
        Set(local, "get_Type", type);
        Set(local, "get_IsMutable", false);
        Set(local, "get_IsConst", false);
        Set(local, "get_Locations", ImmutableArray<Location>.Empty);
        Set(local, "get_DeclaringSyntaxReferences", ImmutableArray<SyntaxReference>.Empty);
        var item = new BoundVariableDeclarator(local, null, fixedPinnedLocal: local);
        var block = new BoundBlockStatement([new BoundLocalDeclarationStatement([item], true)], [local], false);

        var visitor = new Lowerer(_owner, context, null);
        var output = Assert.IsType<BoundBlockStatement>(visitor.VisitStatement(block));
        Assert.False(output.IntroduceILScope);
        if (exceptionHandling)
            Assert.Empty(output.LocalsToDispose);
        else
            Assert.Same(local, Assert.Single(output.LocalsToDispose));
    }

    [Fact]
    public void IndexerStatementPreservesCaptureOrderAndWritesOnce()
    {
        var visitor = new Lowerer(_owner, _types, null);
        var type = Named("App", "Value");
        var indexer = Make<PropertySymbol>(SymbolKind.Property, "Item");
        Set(indexer, "get_Type", type);
        var value = new BoundDefaultValueExpression(type);
        var first = new BoundUnitExpression(_types.UnitTypeSymbol);
        var second = new BoundUnitExpression(_types.UnitTypeSymbol);
        var access = new BoundIndexerAccessExpression(value, [], indexer,
            [new BoundExpressionStatement(first), new BoundExpressionStatement(second)]);
        var input = new BoundAssignmentStatement(new BoundIndexerAssignmentExpression(access, value, _types.UnitTypeSymbol));

        var block = Assert.IsType<BoundBlockStatement>(visitor.VisitStatement(input));
        var statements = block.Statements.ToArray();
        Assert.Equal(3, statements.Length);
        Assert.Same(first, Assert.IsType<BoundExpressionStatement>(statements[0]).Expression);
        Assert.Same(second, Assert.IsType<BoundExpressionStatement>(statements[1]).Expression);
        var write = Assert.IsType<BoundIndexerAssignmentExpression>(Assert.IsType<BoundAssignmentStatement>(statements[2]).Expression);
        Assert.Empty(write.Left.Captures);
        Assert.Same(value, write.Right);
    }

    [Fact]
    public void MissingMonitorContractKeepsBindingErrorNode()
    {
        var visitor = new Lowerer(_owner, _types, null);
        var node = new BoundLockStatement(new BoundUnitExpression(_types.UnitTypeSymbol), new BoundBlockStatement([]));
        Assert.Same(node, visitor.VisitStatement(node));
    }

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
