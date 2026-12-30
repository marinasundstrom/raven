using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Targets;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "DotNet")]
public sealed class AsyncRethrowTests
{
    private readonly NamedTypeSymbol _exception = Named("Core", "System.Exception");

    [Fact]
    public void DispatchSelectsTheInstanceThrowAndStaticCaptureOverloads()
    {
        var type = Named("Core", "System.Runtime.ExceptionServices.ExceptionDispatchInfo");
        var capture = Method("Capture", true, true);
        var instanceThrow = Method("Throw", false, false);
        Set(type, "GetMembers", new Func<object?[]?, object?>(args => args![0] switch
        {
            "Capture" => ImmutableArray.Create<Symbol>(Method("Capture", false, true), capture),
            "Throw" => ImmutableArray.Create<Symbol>(Method("Throw", true, true), instanceThrow),
            _ => throw new InvalidOperationException()
        }));

        var dispatch = DotNetExceptionDispatch.Resolve(type);
        Assert.Same(type, dispatch.Type);
        Assert.Same(capture, dispatch.Capture);
        Assert.Same(instanceThrow, dispatch.Throw);
    }

    [Fact]
    public void MovedHandlerRestoresOnlyItsOwnRethrow()
    {
        var bare = new BoundThrowStatement(null);
        var nested = new BoundCatchClause(_exception, null, null, null, new BoundBlockStatement([bare]));
        var inner = new BoundTryStatement(new BoundBlockStatement([bare]), [nested], null);
        var body = new BoundBlockStatement([inner]);
        Assert.True(AsyncRethrowRewriter.ContainsRethrow(body));

        var rewriter = Rewriter();
        var moved = Assert.IsType<BoundBlockStatement>(rewriter.VisitBlockStatement(body));
        Assert.False(AsyncRethrowRewriter.ContainsRethrow(moved));
        Assert.Same(nested, rewriter.VisitCatchClause(nested));
        Assert.True(AsyncRethrowRewriter.ContainsRethrow(nested.Block));
    }

    [Fact]
    public void NestedCatchAndCallableDoNotRequireCapturingTheOuterException()
    {
        var bare = new BoundThrowStatement(null);
        var nested = new BoundCatchClause(_exception, null, null, null, new BoundBlockStatement([bare]));
        var explicitThrow = new BoundThrowStatement(new BoundDefaultValueExpression(_exception));
        var inner = new BoundTryStatement(new BoundBlockStatement([explicitThrow]), [nested], null);
        var method = Make<MethodSymbol>(SymbolKind.Method, "Nested");
        var lambda = new BoundFunctionExpression([], _exception, new BoundBlockExpression([bare], _exception), method, _exception, [], []);
        var block = new BoundBlockStatement([inner, new BoundExpressionStatement(lambda), new BoundFunctionStatement(method)]);
        Assert.False(AsyncRethrowRewriter.ContainsRethrow(block));
        Assert.Same(lambda, Rewriter().VisitFunctionExpression(lambda));
    }

    private AsyncRethrowRewriter Rewriter()
    {
        var type = Named("Core", "ExceptionDispatchInfo");
        var dispatch = new DotNetExceptionDispatch(type, Method("Capture", true, true), Method("Throw", false, false));
        var local = Make<LocalSymbol>(SymbolKind.Local, "pending");
        Set(local, "get_Type", type);
        return new AsyncRethrowRewriter(dispatch, local, _exception);
    }

    private static MethodSymbol Method(string name, bool isStatic, bool hasParameter)
    {
        var method = Make<MethodSymbol>(SymbolKind.Method, name);
        var unit = Named("Core", "Unit");
        Set(unit, "get_IsValueType", true);
        Set(method, "get_ReturnType", unit);
        Set(method, "get_IsStatic", isStatic);
        Set(method, "get_Parameters", hasParameter
            ? ImmutableArray.Create(Make<ParameterSymbol>(SymbolKind.Parameter, "exception"))
            : ImmutableArray<ParameterSymbol>.Empty);
        return method;
    }
}
