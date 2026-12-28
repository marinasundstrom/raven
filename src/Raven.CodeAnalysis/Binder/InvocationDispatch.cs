using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface InvocationDispatchServices : MethodGroupServices
{
    bool CheckDelegate(MethodSymbol method, Location location);
    ImmutableArray<MethodSymbol> AccessibleMethods(ImmutableArray<MethodSymbol> methods, Location location);
    ImmutableArray<MethodSymbol> NamespaceMethods(NamespaceSymbol owner, string name);
    bool AmbiguousCase(InvocationExpressionSyntax syntax, string name);
    BoundExpression ConstructOn(NamedTypeSymbol type, InvocationExpressionSyntax syntax, BoundExpression? receiver);
    BoundExpression[] ConvertCall(MethodSymbol method, BoundArgument[] arguments, InvocationExpressionSyntax syntax);
}

internal static class InvocationDispatch
{
    internal static BoundExpression Bind(InvocationDispatchServices host, BoundExpression? receiver,
        string name, InvocationExpressionSyntax syntax)
    {
        var scope = host.Scope;
        var diagnostics = scope.Diagnostics;
        var source = syntax.Expression;
        var error = scope.Compilation.ErrorTypeSymbol;
        var inputs = syntax.ArgumentList.Arguments;

        if (name == "Invoke" && receiver is not null &&
            receiver.Type.UnwrapLiteralType() is NamedTypeSymbol { TypeKind: TypeKind.Delegate } type &&
            type.GetDelegateInvokeMethod() is { } invoke)
            return BindDelegate(host, receiver, invoke, syntax);

        var methods = receiver switch
        {
            BoundNamespaceExpression ns => host.NamespaceMethods(ns.Namespace, name),
            BoundTypeExpression owner => new SymbolQuery(name, owner.Type, IsStatic: true).LookupMethods(scope).ToImmutableArray(),
            null => new SymbolQuery(name).LookupMethods(scope).ToImmutableArray(),
            _ => new SymbolQuery(name, receiver.Type, IsStatic: false).LookupMethods(scope).ToImmutableArray()
        };

        if (methods.IsDefaultOrEmpty)
        {
            if (receiver is null && host.AmbiguousCase(syntax, name))
                return new BoundErrorExpression(error, null, BoundExpressionReason.Ambiguous);
            if (FindType(scope, receiver, name) is { } constructorType)
                return host.ConstructOn(constructorType, syntax, receiver);

            var location = source.GetLocation();
            if (receiver is BoundNamespaceExpression ns)
                diagnostics.ReportTypeOrNamespaceNameDoesNotExistInTheNamespace(name, ns.Namespace.Name, location);
            else if (receiver is null)
                diagnostics.ReportTheNameDoesNotExistInTheCurrentContext(name, location);
            else if (receiver is not BoundTypeExpression && name == "Invoke")
                ConditionalChainBinding.ReportInvalidCall(diagnostics, source, location);
            else
                diagnostics.ReportMemberDoesNotContainDefinition(receiver.Type!.Name, name, location);
            return new BoundErrorExpression(error, null, BoundExpressionReason.NotFound);
        }

        // Even inaccessible groups supply contextual types for argument diagnostics.
        var call = syntax.GetLocation();
        var accessible = host.AccessibleMethods(methods, receiver is BoundNamespaceExpression ? call : source.GetLocation());
        var candidates = accessible.IsDefaultOrEmpty ? methods : accessible;
        var qualifier = receiver is BoundNamespaceExpression ? null : receiver;
        var instance = qualifier is BoundTypeExpression ? null : qualifier;
        var hints = MethodGroupBinding.Filter(scope.Compilation, candidates, inputs.Count, qualifier);
        var arguments = InvocationArgumentBinding.Bind(host, hints, inputs, out var failed, instance, null, []);
        if (failed)
            return ArgumentError(methods);
        if (accessible.IsDefaultOrEmpty)
            return new BoundErrorExpression(error, null, BoundExpressionReason.Inaccessible);

        var result = OverloadResolver.ResolveOverload(accessible, arguments, scope.Compilation,
            binder: scope, receiver: instance, canBindLambda: host.Compatible, callSyntax: syntax);
        if (result.Method is { } method)
        {
            host.ReportUse(method, call);
            var converted = host.ConvertCall(method, arguments, syntax);
            if (receiver is BoundNamespaceExpression && method.ContainingType is { } container)
                qualifier = new BoundTypeExpression(container);
            return new BoundInvocationExpression(method, converted, qualifier);
        }
        if (result.IsAmbiguous)
        {
            diagnostics.ReportCallIsAmbiguous(name, result.AmbiguousCandidates, call);
            return new BoundErrorExpression(error, null, BoundExpressionReason.Ambiguous,
                ImmutableArray<Symbol>.CastUp(result.AmbiguousCandidates));
        }

        // Only unqualified and static calls can retry a rejected group as a constructor.
        if (receiver is null or BoundTypeExpression && FindType(scope, receiver, name) is { } fallback)
            return host.ConstructOn(fallback, syntax, receiver);

        ArgumentDiagnostics.ReportSuppressed(diagnostics, arguments);
        if (!ArgumentDiagnostics.HasErrors(diagnostics, arguments, inputs) && !host.ConstraintFailure(result, call))
            diagnostics.ReportNoOverloadForMethod("method", name, arguments.Length, call);
        return new BoundErrorExpression(error, null, BoundExpressionReason.OverloadResolutionFailed);
    }

    private static BoundExpression BindDelegate(InvocationDispatchServices host, BoundExpression receiver,
        MethodSymbol invoke, InvocationExpressionSyntax syntax)
    {
        var scope = host.Scope;
        var error = scope.Compilation.ErrorTypeSymbol;
        if (!host.CheckDelegate(invoke, syntax.Expression.GetLocation()))
            return new BoundErrorExpression(error, null, BoundExpressionReason.Inaccessible);

        var methods = ImmutableArray.Create(invoke);
        var inputs = syntax.ArgumentList.Arguments;
        var arguments = InvocationArgumentBinding.Bind(host, methods, inputs, out var failed, null, null, []);
        if (failed)
            return ArgumentError(methods);

        var call = syntax.GetLocation();
        if (!OverloadArgumentMapper.Accepts(invoke, receiver, arguments))
        {
            ArgumentDiagnostics.ReportSuppressed(scope.Diagnostics, arguments);
            if (!ArgumentDiagnostics.HasErrors(scope.Diagnostics, arguments, inputs))
                scope.Diagnostics.ReportNoOverloadForMethod("method", "Invoke", arguments.Length, call);
            return new BoundErrorExpression(error, null, BoundExpressionReason.OverloadResolutionFailed);
        }

        var converted = host.ConvertCall(invoke, arguments, syntax);
        host.ReportUse(invoke, call);
        return new BoundInvocationExpression(invoke, converted, receiver);
    }

    private static NamedTypeSymbol? FindType(Binder scope, BoundExpression? receiver, string name)
        => receiver switch
        {
            BoundNamespaceExpression ns => ns.Namespace.GetMembers(name).OfType<NamedTypeSymbol>().FirstOrDefault(),
            BoundTypeExpression owner => owner.TypeSymbol.GetMembers(name).OfType<NamedTypeSymbol>().FirstOrDefault(),
            null when scope.LookupType(name) is NamedTypeSymbol { TypeKind: not TypeKind.Error } type => type,
            _ => null
        };

    private static BoundErrorExpression ArgumentError(ImmutableArray<MethodSymbol> methods)
        => new(methods[0].ReturnType, methods[0], BoundExpressionReason.ArgumentBindingFailed,
            ImmutableArray<Symbol>.CastUp(methods));
}
