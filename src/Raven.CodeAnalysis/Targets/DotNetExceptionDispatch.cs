using System.Linq;

namespace Raven.CodeAnalysis.Targets;

internal readonly record struct DotNetExceptionDispatch(NamedTypeSymbol Type, MethodSymbol Capture, MethodSymbol Throw)
{
    internal static DotNetExceptionDispatch Resolve(NamedTypeSymbol type)
    {
        var capture = type.GetMembers("Capture").OfType<MethodSymbol>()
            .Single(static method => method.IsStatic && method.Parameters.Length == 1);
        var dispatchThrow = type.GetMembers("Throw").OfType<MethodSymbol>()
            .Single(static method => !method.IsStatic && method.Parameters.IsEmpty);
        return new DotNetExceptionDispatch(type, capture, dispatchThrow);
    }

    internal BoundBlockStatement Rethrow(LocalSymbol dispatchInfo, TypeSymbol exceptionType)
        => new([
            new BoundExpressionStatement(new BoundInvocationExpression(Throw, [], new BoundLocalAccess(dispatchInfo))),
            // ExceptionDispatchInfo.Throw never returns. Keep a terminal path for the verifier.
            new BoundThrowStatement(new BoundDefaultValueExpression(exceptionType))
        ]);
}
