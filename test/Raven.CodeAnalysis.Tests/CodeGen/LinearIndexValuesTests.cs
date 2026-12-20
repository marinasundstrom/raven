using System.Collections.Immutable;

using Raven.CodeAnalysis.CodeGen.Portable;
using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.CodeGen;

[Trait("Target", "Shared")]
public sealed class LinearIndexValuesTests
{
    private struct Emitter : LinearIndexEmitter
    {
        public BoundExpression? Value;
        public BoundExpression? Rejected;
        public RuntimeFailureContract? FailureContract => null;
        public NamespaceSymbol FailureNamespace => throw new InvalidOperationException();

        public bool IndexValue(BoundExpression expression)
        {
            Value = expression;
            return true;
        }

        public bool RejectIndex(string detail, BoundExpression expression)
        {
            Rejected = expression;
            return false;
        }
    }

    private readonly NamedTypeSymbol integer = Named("Core", "System.Int32");
    private readonly NamedTypeSymbol index = Named("Core", "System.Index");
    private readonly NamedTypeSymbol range = Named("Core", "System.Range");
    private readonly LinearIndexValues values;

    public LinearIndexValuesTests()
    {
        Set(integer, "get_SpecialType", SpecialType.System_Int32);
        Set(index, "get_IsValueType", true);
        var operators = Make<BinaryOperatorServices>(SymbolKind.Assembly, "Core");
        Set(operators, "GetSpecialType", integer);
        values = new(Make<MethodSymbol>(SymbolKind.Method, "Read"), operators, null);
    }

    private static ParameterSymbol Parameter(TypeSymbol type, RefKind kind = RefKind.None)
    {
        var parameter = Make<ParameterSymbol>(SymbolKind.Parameter, "value");
        Set(parameter, "get_RefKind", kind);
        Set(parameter, "get_Type", type);
        return parameter;
    }

    private MethodSymbol Factory(RefKind kind = RefKind.None)
    {
        var factory = Make<MethodSymbol>(SymbolKind.Method, "FromStart");
        Set(factory, "get_IsStatic", true);
        Set(factory, "get_IsGenericMethod", false);
        Set(factory, "get_ReturnType", index);
        Set(factory, "get_Parameters", ImmutableArray.Create(Parameter(integer, kind)));
        return factory;
    }

    private BoundIndexExpression Endpoint() => new(new BoundDefaultValueExpression(integer), false, index);

    [Fact]
    public void Index_IgnoresByRefOverloadAndPreservesOperand()
    {
        var factory = Factory();
        Set(index, "GetMembers", ImmutableArray.Create<Symbol>(Factory(RefKind.Ref), factory));
        var endpoint = Endpoint();
        var emitter = new Emitter();
        Assert.True(values.Index(ref emitter, endpoint, index));
        var call = Assert.IsType<BoundInvocationExpression>(emitter.Value);
        Assert.Same(factory, call.Method);
        Assert.Same(endpoint.Value, Assert.Single(call.Arguments));
    }

    [Fact]
    public void Index_RejectsAmbiguousFactoriesAtOriginalExpression()
    {
        Set(index, "GetMembers", ImmutableArray.Create<Symbol>(Factory(), Factory()));
        var endpoint = Endpoint();
        var emitter = new Emitter();
        Assert.False(values.Index(ref emitter, endpoint, index));
        Assert.Same(endpoint, emitter.Rejected);
        Assert.Null(emitter.Value);
    }

    [Fact]
    public void Range_PreservesEndpointOrder()
    {
        var constructor = Make<MethodSymbol>(SymbolKind.Method, ".ctor");
        Set(constructor, "get_IsStatic", false);
        Set(constructor, "get_ContainingType", range);
        Set(constructor, "get_Parameters", ImmutableArray.Create(Parameter(index), Parameter(index)));
        Set(range, "get_Constructors", ImmutableArray.Create(constructor));
        var expression = new BoundRangeExpression(Endpoint(), Endpoint(), range);
        var emitter = new Emitter();
        Assert.True(values.Range(ref emitter, expression, range));
        var creation = Assert.IsType<BoundObjectCreationExpression>(emitter.Value);
        Assert.Same(constructor, creation.Constructor);
        Assert.Collection(creation.Arguments, first => Assert.Same(expression.Left, first), last => Assert.Same(expression.Right, last));
    }

    [Fact]
    public void Range_RejectsMissingAllGetter()
    {
        Set(range, "GetMembers", ImmutableArray<Symbol>.Empty);
        var expression = new BoundRangeExpression(null, null, range);
        var emitter = new Emitter();
        Assert.False(values.Range(ref emitter, expression, range));
        Assert.Same(expression, emitter.Rejected);
        Assert.Null(emitter.Value);
    }
}
