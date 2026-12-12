using System.Collections.Immutable;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;
using static Raven.CodeAnalysis.Tests.Symbols.UseDisposalContractTests;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class AsyncCleanupLoweringContractTests
{
    private readonly Services _services = new();
    private readonly NamedTypeSymbol _machine = Named("Core", "Machine");
    private readonly FieldSymbol _state = Field("state", Named("Core", "Int32"));
    private readonly FieldSymbol _builder = Field("builder", Named("Core", "Builder"));

    private static FieldSymbol Field(string name, TypeSymbol type)
    {
        var field = Make<FieldSymbol>(SymbolKind.Field, name);
        Set(field, "get_Type", type);
        return field;
    }

    private MethodSymbol Method(string name)
    {
        var method = Make<MethodSymbol>(SymbolKind.Method, name);
        Set(_services.Unit, "get_IsValueType", true);
        Set(method, "get_ReturnType", _services.Unit);
        Set(method, "GetReturnTypeAttributes", ImmutableArray<AttributeData>.Empty);
        return method;
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void FaultAndCancellationRespectResourceLifetimeAndBuilderKind(bool fault)
    {
        Set(_machine, "get_IsValueType", fault);
        Set(_builder.Type, "get_IsValueType", !fault);
        var (type, dispose) = Protocol("IDisposable");
        Set(type, "get_IsReferenceType", false);
        Set(type, "get_IsValueType", true);
        _services.Types[("System.IDisposable", null)] = type;
        var first = Field("first", type);
        var second = Field("second", type);
        ImmutableArray<FieldSymbol> resources = [first, second];
        var cleanup = new AsyncCleanupLowering(_services, _machine);
        var method = Method(fault ? "SetException" : "SetCancelled");
        var exception = Make<LocalSymbol>(SymbolKind.Local, "ex");
        Set(exception, "get_Type", Named("Core", "Exception"));
        BoundBlockStatement block;
        if (fault)
        {
            var handler = cleanup.Catch(exception, _state, _builder, method, resources);
            Assert.Same(exception, handler.Local);
            Assert.Same(exception.Type, handler.ExceptionType);
            block = handler.Block;
        }
        else
        {
            block = cleanup.Cancel(_state, _builder, method, resources);
        }

        var statements = block.Statements.ToArray();
        Assert.Equal(5, statements.Length);
        var state = Write(statements[fault ? 0 : 2]);
        Assert.Same(_state, state.Field);
        Assert.Equal(-2, Assert.IsType<BoundLiteralExpression>(state.Right).Value);
        CheckResource(statements[fault ? 1 : 0], second);
        CheckResource(statements[fault ? 2 : 1], first);
        var completion = Call(statements[3]);
        Assert.Same(method, completion.Method);
        Assert.Equal(!fault, completion.RequiresReceiverAddress);
        Assert.Same(_builder, Assert.IsType<BoundMemberAccessExpression>(completion.Receiver).Member);
        if (fault)
            Assert.Same(exception, Assert.IsType<BoundLocalAccess>(Assert.Single(completion.Arguments)).Local);
        else
            Assert.Empty(completion.Arguments);
        Assert.Null(Assert.IsType<BoundReturnStatement>(statements[4]).Expression);

        void CheckResource(BoundStatement statement, FieldSymbol resource)
        {
            var body = Assert.IsType<BoundBlockStatement>(statement).Statements.ToArray();
            Assert.Equal(2, body.Length);
            var call = Call(body[0]);
            Assert.Same(dispose, call.Method);
            Assert.Same(resource, Assert.IsType<BoundMemberAccessExpression>(call.Receiver).Member);
            var clear = Write(body[1]);
            Assert.Same(resource, clear.Field);
            Assert.Equal(fault, clear.RequiresReceiverAddress);
            Assert.Same(type, Assert.IsType<BoundDefaultValueExpression>(clear.Right).Type);
        }
    }

    [Fact]
    public void NullGuardCoversBothDisposalAndClearingOfAReference()
    {
        Set(_machine, "get_IsValueType", false);
        var (type, dispose) = Protocol("IDisposable");
        Set(dispose, "get_DeclaringSyntaxReferences", ImmutableArray<SyntaxReference>.Empty);
        Set(dispose, "get_TypeArguments", ImmutableArray<TypeSymbol>.Empty);
        Set(dispose, "get_Arity", 0);
        Set(dispose, "get_MethodKind", MethodKind.Ordinary);
        Set(dispose, "get_ContainingType", type);
        Set(dispose, "get_ContainingSymbol", type);
        Set(type, "get_IsReferenceType", true);
        Set(type, "get_EnumUnderlyingType", null);
        Set(type, "get_BaseType", null);
        Set(type, "get_IsNullable", false);
        Set(type, "get_AllInterfaces", ImmutableArray<NamedTypeSymbol>.Empty);
        Set(type, "get_Interfaces", ImmutableArray<NamedTypeSymbol>.Empty);
        Set(type, "get_IsValueType", false);
        _services.Types[("System.IDisposable", null)] = type;
        var resource = Field("resource", type);
        var statements = new List<BoundStatement>();
        new AsyncCleanupLowering(_services, _machine).AppendResource(statements, resource);
        var guard = Assert.IsType<BoundIfStatement>(Assert.Single(statements));
        var test = Assert.IsType<BoundBinaryExpression>(guard.Condition);
        Assert.Same(resource, Assert.IsType<BoundMemberAccessExpression>(test.Left).Member);
        Assert.Null(Assert.IsType<BoundLiteralExpression>(test.Right).Value);
        var body = Assert.IsType<BoundBlockStatement>(guard.ThenNode);
        Assert.Collection(body.Statements, s => Assert.Same(dispose, Call(s).Method),
            s => Assert.Same(resource, Write(s).Field));
    }

    [Fact]
    public void UnresolvedResourceDoesNotPreventFaultCompletion()
    {
        Set(_machine, "get_IsValueType", false);
        var exception = Make<LocalSymbol>(SymbolKind.Local, "ex");
        Set(exception, "get_Type", Named("Core", "Exception"));
        var missing = Field("error", Make<TypeSymbol>(SymbolKind.Type, "missing", TypeKind.Error));
        var cleanup = new AsyncCleanupLowering(_services, _machine);
        var handler = cleanup.Catch(exception, _state, _builder, null, [missing]);
        Assert.Collection(handler.Block.Statements, s => Assert.Same(_state, Write(s).Field),
            s => Assert.IsType<BoundReturnStatement>(s));
        Assert.Empty(_services.Lookups);
    }

    private static BoundFieldAssignmentExpression Write(BoundStatement statement) =>
        Assert.IsType<BoundFieldAssignmentExpression>(Assert.IsType<BoundAssignmentStatement>(statement).Expression);

    private static BoundInvocationExpression Call(BoundStatement statement) =>
        Assert.IsType<BoundInvocationExpression>(Assert.IsType<BoundExpressionStatement>(statement).Expression);
}
