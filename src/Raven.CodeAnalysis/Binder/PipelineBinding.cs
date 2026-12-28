using System;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface PipelineServices : InvocationArgumentServices, ArgumentConversionServices, MemberAssignmentServices
{
    BoundExpression Ordinary(ExpressionSyntax expression);
    ImmutableArray<TypeSymbol>? TypeArguments(GenericNameSyntax generic);
    BoundExpression Group(BoundExpression? receiver, ImmutableArray<MethodSymbol> methods, Location location);
    void Remember(FunctionExpressionSyntax lambda, NamedTypeSymbol type);
    ImmutableArray<MethodSymbol> FilterExtensions(ImmutableArray<MethodSymbol> methods,
        SeparatedSyntaxList<ArgumentSyntax> arguments, BoundExpression receiver);
    void Record(ExpressionSyntax expression, ImmutableArray<MethodSymbol> methods, int index, TypeSymbol? receiver);
    BoundArgument[]? Arguments(SeparatedSyntaxList<ArgumentSyntax> arguments, MethodSymbol? method, BoundExpression receiver);
    bool Compatible(ParameterSymbol parameter, BoundFunctionExpression lambda);
    bool Accessible(MethodSymbol method, Location location);
    void ReportUse(MethodSymbol method, Location location);
    bool ConstraintFailure(OverloadResolutionResult result, Location location);
    void ReportSuppressed(BoundArgument[] arguments);
}

internal readonly struct PipelineBinding(PipelineServices host, DiagnosticBag diagnostics,
    InfixOperatorExpressionSyntax syntax, BoundExpression value)
{
    internal BoundExpression Bind()
    {
        if (value is BoundErrorExpression)
            return value;
        var call = syntax.Right as InvocationExpressionSyntax;
        var target = PipelineTargetBinding.Bind(host, call?.Expression ?? syntax.Right, value, call is null, out var types);
        if (target is BoundErrorExpression)
            return target;
        if (target is BoundMethodGroupExpression group)
            return Group(group, call, types);
        if (target is BoundMemberAccessExpression { Member: MethodSymbol method } member)
            return Method(member, method, call);

        var arguments = call is null ? [] : host.Arguments(call.ArgumentList.Arguments, null, value);
        if (arguments is null)
            return FailedArguments();
        var raw = target.Type;
        if ((raw.UnwrapLiteralType() ?? raw) is NamedTypeSymbol { TypeKind: TypeKind.Delegate } type)
        {
            if (type.GetDelegateInvokeMethod() is not { } invoke)
                return Invalid(syntax.Right);
            if (!host.Accessible(invoke, syntax.Right.GetLocation()))
                return host.Factory.ErrorExpression(reason: BoundExpressionReason.Inaccessible);
            return Direct(invoke, target, arguments, false);
        }
        if (call is not null)
            return Invalid(call.Expression);
        if (target is BoundMemberAccessExpression { Member: PropertySymbol } or BoundPropertyAccess)
            return MemberAssignmentBinding.Bind(host, diagnostics, target, syntax.Right, syntax.Left, value);
        diagnostics.ReportPipeRequiresInvocation(syntax.OperatorToken.GetLocation());
        return host.Factory.ErrorExpression(reason: BoundExpressionReason.NotFound);
    }

    private BoundExpression Group(BoundMethodGroupExpression group, InvocationExpressionSyntax? call,
        ImmutableArray<TypeSymbol> types)
    {
        var extensions = Select(group.Methods, true, false);
        var arguments = call is null ? [] : GroupArguments(group.Methods, extensions, call.ArgumentList.Arguments, types);
        if (arguments is null)
            return FailedArguments();

        var name = group.Methods[0].Name;
        var scope = host.Scope;
        OverloadResolutionResult? failedExtension = null;
        if (!extensions.IsEmpty && OverloadArgumentMapper.IsExtensionReceiver(value))
        {
            var result = OverloadResolver.ResolveOverload(extensions, arguments, scope.Compilation, binder: scope,
                receiver: value, canBindLambda: host.Compatible, callSyntax: syntax.Right, explicitTypeArguments: types);
            if (result.Success)
                return Extension(result.Method!, group.Receiver, arguments);
            if (result.IsAmbiguous)
                return Ambiguous(name, result);
            failedExtension = result;
        }

        var methods = Select(group.Methods, false, true);
        var all = Prepend(arguments);
        if (!methods.IsEmpty)
        {
            var result = OverloadResolver.ResolveOverload(methods, all, scope.Compilation, binder: scope,
                canBindLambda: host.Compatible, callSyntax: syntax.Right, explicitTypeArguments: types);
            if (result.Success)
                return Invoke(result.Method!, group.Receiver, all, true);
            if (result.IsAmbiguous)
                return Ambiguous(name, result);
            if (host.ConstraintFailure(result, syntax.Right.GetLocation()))
                return host.Factory.ErrorExpression(reason: BoundExpressionReason.OverloadResolutionFailed);
        }
        if (failedExtension is { } failure && host.ConstraintFailure(failure, syntax.Right.GetLocation()))
            return host.Factory.ErrorExpression(reason: BoundExpressionReason.OverloadResolutionFailed);
        return NoMatch(name, all);
    }

    private BoundArgument[]? GroupArguments(ImmutableArray<MethodSymbol> methods, ImmutableArray<MethodSymbol> extensions,
        SeparatedSyntaxList<ArgumentSyntax> arguments, ImmutableArray<TypeSymbol> types)
    {
        if (arguments.Count == 0)
            return [];
        var candidates = host.FilterExtensions(extensions, arguments, value);
        if (!candidates.IsDefaultOrEmpty)
        {
            for (var i = 0; i < arguments.Count; i++)
            {
                var expression = arguments[i].Expression;
                candidates = LambdaCandidates.Filter(host, candidates, i, expression, true, arguments.Count);
                host.Record(expression, candidates, i, value.Type);
            }
            var bound = InvocationArgumentBinding.Bind(host, candidates, arguments, out var failed, value, null, types);
            if (!failed)
                return bound;
            if (host.Arguments(arguments, null, value) is { } fallback)
                return fallback;
        }

        // The source occupies parameter zero on ordinary methods.
        var ordinary = Select(methods, false, false);
        if (ordinary.IsEmpty)
            return host.Arguments(arguments, null, value);
        for (var i = 0; i < arguments.Count; i++)
            ordinary = LambdaCandidates.Filter(host, ordinary, i + 1, arguments[i].Expression, false, arguments.Count + 1);
        return StaticArguments(ordinary, arguments, types);
    }

    private BoundArgument[]? StaticArguments(ImmutableArray<MethodSymbol> methods, SeparatedSyntaxList<ArgumentSyntax> arguments,
        ImmutableArray<TypeSymbol> types)
    {
        var bound = InvocationArgumentBinding.Bind(host, methods, arguments, out var failed, null, value.Type, types);
        return failed ? null : bound;
    }

    private BoundExpression Method(BoundMemberAccessExpression member, MethodSymbol method, InvocationExpressionSyntax? call)
    {
        BoundArgument[]? bound = [];
        if (call is not null)
        {
            var arguments = call.ArgumentList.Arguments;
            var methods = ImmutableArray.Create(method);
            if (method.IsExtensionMethod)
            {
                for (var i = 0; i < arguments.Count; i++)
                    host.Record(arguments[i].Expression, methods, i, value.Type);
                bound = host.Arguments(arguments, method, value);
            }
            else
                bound = StaticArguments(methods, arguments, []);
        }
        if (bound is null)
            return FailedArguments();
        if (method.IsExtensionMethod && OverloadArgumentMapper.IsExtensionReceiver(value))
            return Extension(method, member.Receiver, bound);
        return method.IsStatic ? Direct(method, member.Receiver, bound, true) : Invalid(syntax.Right);
    }

    private BoundExpression Extension(MethodSymbol method, BoundExpression? receiver, BoundArgument[] arguments)
    {
        host.ReportUse(method, syntax.Right.GetLocation());
        var parameters = method.Parameters;
        var source = ArgumentConversion.Single(host, diagnostics, value, parameters[0], syntax.Left, false);
        var converted = parameters.Length == 1 ? [] : ArgumentConversion.Convert(host, diagnostics,
            parameters.RemoveAt(0), arguments, syntax.Right, parameters[0], syntax.Left);
        return new BoundInvocationExpression(method, converted, receiver, source);
    }

    private BoundExpression Direct(MethodSymbol method, BoundExpression? receiver, BoundArgument[] arguments, bool report)
    {
        var all = Prepend(arguments);
        return OverloadArgumentMapper.SupportsArgumentCount(method.Parameters, all.Length)
            ? Invoke(method, receiver, all, report) : NoMatch(method.Name, all);
    }

    private BoundExpression Invoke(MethodSymbol method, BoundExpression? receiver, BoundArgument[] all, bool report)
    {
        if (report)
            host.ReportUse(method, syntax.Right.GetLocation());
        // A leading params parameter can consume both the piped value and the explicit arguments.
        var converted = ArgumentConversion.Convert(host, diagnostics, method.Parameters, all, syntax.Right, null, null);
        return new BoundInvocationExpression(method, converted, receiver);
    }

    private BoundArgument[] Prepend(BoundArgument[] arguments)
    {
        var all = new BoundArgument[arguments.Length + 1];
        all[0] = new BoundArgument(value, RefKind.None, null, syntax.Left);
        Array.Copy(arguments, 0, all, 1, arguments.Length);
        return all;
    }

    // Reuse the original array whenever the entire group matches.
    private static ImmutableArray<MethodSymbol> Select(ImmutableArray<MethodSymbol> methods, bool extension, bool requireStatic)
    {
        ImmutableArray<MethodSymbol>.Builder? selected = null;
        for (var i = 0; i < methods.Length; i++)
        {
            var method = methods[i];
            if (method.IsExtensionMethod == extension && (!requireStatic || method.IsStatic))
                selected?.Add(method);
            else if (selected is null)
            {
                selected = ImmutableArray.CreateBuilder<MethodSymbol>();
                selected.AddRange(methods, i);
            }
        }
        return selected?.DrainToImmutable() ?? methods;
    }

    private BoundExpression Invalid(SyntaxNode target)
    {
        diagnostics.ReportInvalidInvocation(target.GetLocation());
        return host.Factory.ErrorExpression(reason: BoundExpressionReason.NotFound);
    }

    private BoundExpression FailedArguments() =>
        host.Factory.ErrorExpression(reason: BoundExpressionReason.ArgumentBindingFailed);

    private BoundExpression NoMatch(string name, BoundArgument[] arguments)
    {
        host.ReportSuppressed(arguments);
        diagnostics.ReportNoOverloadForMethod("method", name, arguments.Length, syntax.Right.GetLocation());
        return host.Factory.ErrorExpression(reason: BoundExpressionReason.OverloadResolutionFailed);
    }

    private BoundExpression Ambiguous(string name, OverloadResolutionResult result)
    {
        diagnostics.ReportCallIsAmbiguous(name, result.AmbiguousCandidates, syntax.Right.GetLocation());
        return host.Factory.ErrorExpression(reason: BoundExpressionReason.Ambiguous,
            candidates: ImmutableArray<Symbol>.CastUp(result.AmbiguousCandidates));
    }
}
