using System.Collections.Immutable;

namespace Raven.CodeAnalysis;

internal static class EnumeratorLowering
{
    internal static BoundInvocationExpression Acquire(MethodSymbol method, BoundExpression collection) =>
        method.IsExtensionMethod
            ? new BoundInvocationExpression(method, [collection], extensionReceiver: collection)
            : new BoundInvocationExpression(method, [], receiver: collection);

    internal static BoundInvocationExpression Call(MethodSymbol method, BoundExpression receiver) =>
        new(method, [], receiver, requiresReceiverAddress: receiver.Type!.IsValueType);

    internal static BoundBlockStatement? Cleanup(UseLoweringServices services, BoundExpression receiver)
    {
        var type = receiver.Type!;
        if (!UseDisposalUtilities.TryResolveUseDisposeMethod(services, type, false, out var method, out _))
        {
            // An open .NET enumerator can implement IDisposable at runtime.
            if (services.DisposalContract is not null || type.IsValueType || type is NamedTypeSymbol { IsClosed: true } ||
                services.GetDisposalType("System.IDisposable") is not { } disposable ||
                !UseDisposalUtilities.TryResolveUseDisposeMethod(services, disposable, false, out method, out _))
                return null;

            receiver = new BoundAsExpression(receiver, disposable, new Conversion(isReference: true));
        }

        var call = new BoundExpressionStatement(Call(method!, receiver));
        var cleanup = new BoundBlockStatement(ImmutableArray.Create<BoundStatement>(call));
        if (type.IsValueType)
            return cleanup;

        var guard = new BoundIfStatement(UseDeclarationLowering.HasResource(services, receiver), cleanup);
        return new BoundBlockStatement(ImmutableArray.Create<BoundStatement>(guard));
    }
}
