using System.Collections.Immutable;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class InvocationLoweringContractTests
{
    private sealed class Context : BoundTreeRewriter, InvocationLoweringServices
    {
        public TypeSymbol UnitType { get; } = Make<NamedTypeSymbol>(SymbolKind.Type, "Unit", TypeKind.Struct);
        public TypeSymbol ErrorType { get; } = Make<NamedTypeSymbol>(SymbolKind.Type, "Error", TypeKind.Class);
        public Symbol Owner { get; } = Make<MethodSymbol>(SymbolKind.Method, "Owner");
        public LoweringTraceLog Log { get; } = new();
        public ILoweringTraceSink? Trace => Log;
        public List<BoundExpression> Visits { get; } = [];
        public BoundExpression? Remove { get; init; }

        public override BoundExpression? VisitExpression(BoundExpression? node)
        {
            if (node is not null)
                Visits.Add(node);
            return ReferenceEquals(node, Remove) ? null : node;
        }

        public LocalSymbol Temporary(string name, TypeSymbol type)
        {
            var local = Make<LocalSymbol>(SymbolKind.Local, name);
            Set(local, "get_Type", type);
            return local;
        }

        internal BoundExpression Lower(BoundInvocationExpression node) => new InvocationLowering(this, this).Lower(node);
    }

    private static MethodSymbol Method(TypeSymbol type, bool extension = false)
    {
        Set(type, "get_IsValueType", true);
        Set(type, "get_BaseType", null);
        var method = Make<MethodSymbol>(SymbolKind.Method, "Call");
        Set(method, "get_ReturnType", type);
        Set(method, "GetReturnTypeAttributes", ImmutableArray<AttributeData>.Empty);
        Set(method, "get_IsExtensionMethod", extension);
        Set(method, "get_IsStatic", extension);
        Set(method, "get_Parameters", ImmutableArray.Create(Make<ParameterSymbol>(SymbolKind.Parameter, "x")));
        return method;
    }

    [Fact]
    public void OmittedCallSkipsAllInputs()
    {
        var context = new Context();
        var value = new BoundUnitExpression(context.UnitType);
        var call = new BoundInvocationExpression(Method(context.UnitType, true), [value], value, value, true, true);
        Assert.Same(context.UnitType, Assert.IsType<BoundUnitExpression>(context.Lower(call)).Type);
        Assert.Empty(context.Visits);
        Assert.Empty(context.Log.ExtensionInvocations);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void ExtensionReceiverIsVisitedOnceAndBecomesFirstArgument(bool shared)
    {
        var context = new Context();
        var receiver = new BoundUnitExpression(context.UnitType);
        var extension = shared ? receiver : new BoundUnitExpression(context.UnitType);
        var argument = new BoundUnitExpression(context.ErrorType);
        var enumerations = 0;
        IEnumerable<BoundExpression> Inputs()
        {
            enumerations++;
            yield return argument;
        }

        var method = Method(context.UnitType, true);
        var call = new BoundInvocationExpression(method, Inputs(), receiver, extension, true);
        var result = Assert.IsType<BoundInvocationExpression>(context.Lower(call));
        Assert.Equal(1, enumerations);
        Assert.Equal<BoundExpression>(shared ? [receiver, argument] : [receiver, argument, extension], context.Visits);
        Assert.Null(result.Receiver);
        Assert.Null(result.ExtensionReceiver);
        Assert.True(result.RequiresReceiverAddress);
        Assert.Equal<BoundExpression>([extension, argument], result.Arguments);
        var trace = Assert.Single(context.Log.ExtensionInvocations);
        Assert.Same(context.Owner, trace.ContainingSymbol);
        Assert.Same(method, trace.Method);
        Assert.Equal(shared, trace.ReceiverCameFromInvocation);
        Assert.Same(context.UnitType, trace.ReceiverType);
        Assert.Equal<TypeSymbol>([context.UnitType, context.ErrorType], trace.ArgumentTypes);
    }

    [Fact]
    public void RemovedReceiverLeavesNoEmptyArgumentSlot()
    {
        var receiver = new BoundUnitExpression(Make<NamedTypeSymbol>(SymbolKind.Type, "T", TypeKind.Struct));
        var context = new Context { Remove = receiver };
        var argument = new BoundUnitExpression(context.UnitType);
        var call = new BoundInvocationExpression(Method(context.UnitType, true), [argument], receiver, receiver);
        var result = Assert.IsType<BoundInvocationExpression>(context.Lower(call));
        Assert.Same(argument, Assert.Single(result.Arguments));
        Assert.Empty(context.Log.ExtensionInvocations);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void StaticQualifierIsRemovedOnlyForCompleteExtensionCall(bool complete)
    {
        var context = new Context();
        var qualifier = new BoundTypeExpression(context.UnitType);
        BoundExpression[] arguments = complete ? [new BoundUnitExpression(context.UnitType)] : [];
        var call = new BoundInvocationExpression(Method(context.UnitType, true), arguments, qualifier);
        var result = Assert.IsType<BoundInvocationExpression>(context.Lower(call));
        Assert.Same(complete ? null : qualifier, result.Receiver);
        Assert.Equal(arguments, result.Arguments);
        Assert.Empty(context.Log.ExtensionInvocations);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void BlockInputsAreStoredInEvaluationOrder(bool extension)
    {
        var context = new Context();
        var receiver = new BoundUnitExpression(context.UnitType);
        var first = new BoundUnitExpression(context.UnitType);
        var block = new BoundBlockExpression([], context.UnitType);
        var call = new BoundInvocationExpression(Method(context.UnitType, extension), [first, block], receiver,
            extension ? receiver : null, true);
        var statements = Assert.IsType<BoundBlockExpression>(context.Lower(call)).Statements.ToArray();
        Assert.Equal(4, statements.Length);
        var stores = statements.Take(3).Cast<BoundLocalDeclarationStatement>().Select(s => s.Declarators.Single()).ToArray();
        Assert.Equal<BoundExpression?>([receiver, first, block], stores.Select(s => s.Initializer));
        var result = Assert.IsType<BoundInvocationExpression>(Assert.IsType<BoundExpressionStatement>(statements.Last()).Expression);
        Assert.True(result.RequiresReceiverAddress);
        Assert.Null(result.ExtensionReceiver);
        Assert.Equal(extension, result.Receiver is null);
        var inputs = extension ? result.Arguments : result.Arguments.Prepend(result.Receiver!);
        Assert.Equal(stores.Select(s => s.Local), inputs.Cast<BoundLocalAccess>().Select(a => a.Local));
    }
}
