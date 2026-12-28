using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis;

internal interface InvocationResolutionServices : InvocationArgumentServices
{
    bool Compatible(ParameterSymbol parameter, BoundFunctionExpression lambda);
    void ReportUse(MethodSymbol method, Location location);
    bool ConstraintFailure(OverloadResolutionResult result, Location location);
    void ReportSuppressed(BoundArgument[] arguments);
}

internal interface MethodGroupServices : InvocationResolutionServices
{
    TypeSymbol? Target(InvocationExpressionSyntax syntax);
    TypeSymbol TypeArgument(TypeSyntax syntax);
    bool ArgumentErrors(BoundArgument[] bound, SeparatedSyntaxList<ArgumentSyntax> arguments);
    BoundExpression Construct(NamedTypeSymbol type, InvocationExpressionSyntax syntax);
    BoundInvocationExpression Invoke(MethodSymbol method, BoundArgument[] arguments, BoundExpression? receiver,
        BoundExpression? extension, SyntaxNode receiverSyntax, InvocationExpressionSyntax syntax);
}

internal sealed class MethodGroupBinding(MethodGroupServices host)
{
    private readonly record struct Site(SyntaxTree Tree, TextSpan Span, int Count, string Receiver, string Candidates);
    private readonly record struct Call(Site Site, string Target, string Selected);
    private readonly record struct Preparation(ImmutableArray<MethodSymbol> Methods, ImmutableArray<TypeSymbol> Types);

    private readonly Dictionary<Site, Preparation> _prepared = new();
    private readonly Dictionary<Call, BoundInvocationExpression> _successful = new();

    internal BoundExpression Bind(DiagnosticBag diagnostics, BoundMethodGroupExpression group, InvocationExpressionSyntax syntax)
    {
        // Speculative binding cannot replay suppressed diagnostics on a later cache hit.
        Call? key = null;
        if (!diagnostics.IsReportingDisabled && syntax.SyntaxTree is { } tree)
        {
            var methods = group.Methods;
            var candidates = methods.Length == 1 ? Identity(methods[0]) : string.Join("|", methods.Select(Identity));
            var site = new Site(tree, syntax.Span, syntax.ArgumentList.Arguments.Count, Identity(group.Receiver?.Type), candidates);
            var call = new Call(site, Identity(host.Target(syntax)), Identity(group.SelectedMethod));
            if (_successful.TryGetValue(call, out var cached))
                return cached;
            key = call;
        }

        var preparation = Prepare(group, syntax, key);
        var arguments = InvocationArgumentBinding.Bind(host, preparation.Methods, syntax.ArgumentList.Arguments,
            out var failed, group.Receiver, null, preparation.Types);
        var scope = host.Scope;
        var name = group.Methods[0].Name;
        var selected = group.SelectedMethod;
        if (failed || group.Receiver is BoundErrorExpression)
        {
            ReportFailure(diagnostics, syntax, arguments, name);
            var symbol = selected ?? group.Methods[0];
            return new BoundErrorExpression(symbol.ReturnType, symbol, BoundExpressionReason.ArgumentBindingFailed,
                ImmutableArray<Symbol>.CastUp(group.Methods));
        }

        var extension = OverloadArgumentMapper.IsExtensionReceiver(group.Receiver) ? group.Receiver : null;
        // Generic selections still need full resolution. Infer them only there.
        if (selected is not null && (!selected.IsGenericMethod || selected.TypeParameters.IsEmpty) &&
            OverloadResolver.ApplyTypeArgumentInference(selected, extension, arguments, scope.Compilation, scope, preparation.Types) is not null &&
            OverloadArgumentMapper.Accepts(selected, extension, arguments))
            return Complete(key, selected, arguments, group.Receiver, extension, syntax);

        var result = OverloadResolver.ResolveOverload(group.Methods, arguments, scope.Compilation, binder: scope,
            receiver: extension, canBindLambda: host.Compatible, callSyntax: syntax, explicitTypeArguments: preparation.Types);
        if (result.Method is { } method)
            return Complete(key, method, arguments, group.Receiver, extension, syntax);
        if (result.IsAmbiguous)
        {
            diagnostics.ReportCallIsAmbiguous(name, result.AmbiguousCandidates, syntax.GetLocation());
            return new BoundErrorExpression(scope.Compilation.ErrorTypeSymbol, null, BoundExpressionReason.Ambiguous,
                ImmutableArray<Symbol>.CastUp(result.AmbiguousCandidates));
        }

        // Rebind against constructor parameters so target-typed members have a context.
        if (scope.LookupType(name) is NamedTypeSymbol type)
            return host.Construct(type, syntax);

        var rejected = group.Methods;
        if (host.ConstraintFailure(result, syntax.GetLocation()))
        {
            if (result.ConstraintFailureCandidate is { } candidate)
                rejected = [candidate];
        }
        else
            ReportFailure(diagnostics, syntax, arguments, name);
        return new BoundErrorExpression(scope.Compilation.ErrorTypeSymbol, null, BoundExpressionReason.OverloadResolutionFailed,
            ImmutableArray<Symbol>.CastUp(rejected));
    }

    private void ReportFailure(DiagnosticBag diagnostics, InvocationExpressionSyntax syntax, BoundArgument[] arguments, string name)
    {
        host.ReportSuppressed(arguments);
        if (!host.ArgumentErrors(arguments, syntax.ArgumentList.Arguments))
            diagnostics.ReportNoOverloadForMethod("method", name, arguments.Length, syntax.GetLocation());
    }

    private BoundInvocationExpression Complete(Call? key, MethodSymbol method, BoundArgument[] arguments,
        BoundExpression? receiver, BoundExpression? extension, InvocationExpressionSyntax syntax)
    {
        var source = syntax.Expression switch
        {
            MemberAccessExpressionSyntax member => member.Expression,
            MemberBindingExpressionSyntax when syntax.Parent is ConditionalAccessExpressionSyntax conditional &&
                conditional.WhenNotNull == syntax => conditional.Expression,
            _ => syntax.Expression
        };
        var invocation = host.Invoke(method, arguments, receiver, extension, source, syntax);
        if (key is { } call)
            _successful[call] = invocation;
        return invocation;
    }

    private Preparation Prepare(BoundMethodGroupExpression group, InvocationExpressionSyntax syntax, Call? key)
    {
        if (key is { } call && _prepared.TryGetValue(call.Site, out var cached))
            return cached;
        var types = ExplicitTypes(syntax.Expression);
        var methods = Filter(host.Scope.Compilation, group.Methods, syntax.ArgumentList.Arguments.Count, group.Receiver);
        var preparation = new Preparation(methods, types);
        if (key is { } store)
            _prepared[store.Site] = preparation;
        return preparation;
    }

    private ImmutableArray<TypeSymbol> ExplicitTypes(ExpressionSyntax expression)
    {
        var generic = expression switch
        {
            MemberBindingExpressionSyntax { Name: GenericNameSyntax binding } => binding,
            MemberAccessExpressionSyntax { Name: GenericNameSyntax member } => member,
            GenericNameSyntax name => name,
            _ => null
        };
        if (generic is null)
            return [];
        var arguments = generic.TypeArgumentList.Arguments;
        var types = ImmutableArray.CreateBuilder<TypeSymbol>(arguments.Count);
        foreach (var argument in arguments)
            types.Add(host.TypeArgument(argument.Type));
        return types.MoveToImmutable();
    }

    private static string Identity(Symbol? symbol) => symbol?.GetShallowLookupIdentityKey() ?? string.Empty;

    // Filtering supplies argument hints only. Keep the original group if no method matches.
    internal static ImmutableArray<MethodSymbol> Filter(Compilation compilation, ImmutableArray<MethodSymbol> methods,
        int count, BoundExpression? receiver)
    {
        if (methods.IsDefaultOrEmpty || methods.Length == 1)
            return methods;
        ImmutableArray<MethodSymbol>.Builder? filtered = null;
        for (var i = 0; i < methods.Length; i++)
        {
            var method = methods[i];
            if (method is not null && Accepts(compilation, method, count, receiver))
                filtered?.Add(method);
            else if (filtered is null)
            {
                filtered = ImmutableArray.CreateBuilder<MethodSymbol>(methods.Length - 1);
                filtered.AddRange(methods, i);
            }
        }
        return filtered is { Count: > 0 } ? filtered.DrainToImmutable() : methods;
    }

    private static bool Accepts(Compilation compilation, MethodSymbol method, int count, BoundExpression? receiver)
    {
        var parameters = method.Parameters;
        var start = 0;
        if (method.IsExtensionMethod && receiver is not null and not BoundTypeExpression)
        {
            if (parameters.IsEmpty)
                return false;
            var target = parameters[0].Type;
            if (!InvocationArgumentInference.ContainsAnyTypeParameter(target, method.TypeParameters))
            {
                if (receiver.Type is not { } source)
                    return false;
                var conversion = compilation.ClassifyConversion(source, target);
                if (!conversion.Exists || !conversion.IsImplicit)
                    return false;
            }
            start = 1;
        }

        var required = 0;
        for (var i = start; i < parameters.Length; i++)
            if (!parameters[i].IsOptional)
                required++;
        var available = parameters.Length - start;
        return available > 0 && parameters[^1].IsVarParams
            ? count >= required - 1 : count >= required && count <= available;
    }
}
