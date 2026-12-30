using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal static class DelegateBinding
{
    internal static BoundDelegateCreationExpression Convert(Binder scope, BoundMethodGroupExpression group,
        NamedTypeSymbol target, SyntaxNode? syntax)
    {
        var selected = group.SelectedMethod;
        var reason = BoundExpressionReason.OverloadResolutionFailed;
        if (target.GetDelegateInvokeMethod() is { } invoke)
        {
            selected = Select(scope, group, invoke, out reason);
            if (syntax is not null)
            {
                if (selected is not null && ConditionalAttributeFacts.HasConditions(selected))
                    scope.Diagnostics.ReportInvalidConditionalUsage("Conditional methods cannot be converted to delegates", syntax.GetLocation());
                if (group.Reason == BoundExpressionReason.None)
                {
                    if (reason == BoundExpressionReason.Ambiguous)
                        scope.Diagnostics.ReportMethodGroupConversionIsAmbiguous(Display(group), syntax.GetLocation());
                    else if (reason == BoundExpressionReason.OverloadResolutionFailed)
                        scope.Diagnostics.ReportNoOverloadMatchesDelegate(Display(group),
                            target.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat), syntax.GetLocation());
                }
            }
        }

        var resolved = new BoundMethodGroupExpression(group.Receiver, group.Methods, group.MethodGroupType,
            () => target, selected, group.Reason == BoundExpressionReason.None ? reason : group.Reason);
        return new BoundDelegateCreationExpression(resolved, target);
    }

    private static MethodSymbol? Select(Binder scope, BoundMethodGroupExpression group, MethodSymbol invoke,
        out BoundExpressionReason reason)
    {
        var services = OverloadResolver.CreateMethodGroupServices(scope);
        MethodSymbol? first = null;
        ImmutableArray<MethodSymbol>.Builder? matches = null;
        foreach (var candidate in group.Methods)
        {
            services.ThrowIfCancellationRequested();
            if (group.Receiver is null && !candidate.IsStatic)
                continue;
            var method = services.ConstructCandidate(candidate, invoke);
            if (method is null || !MethodGroupCompatibility.HasCompatibleSignature(method, invoke, services))
                continue;
            if (first is null)
            {
                first = method;
                continue;
            }
            if (matches is null)
            {
                matches = ImmutableArray.CreateBuilder<MethodSymbol>();
                matches.Add(first);
            }
            matches.Add(method);
        }

        if (matches is null)
        {
            reason = first is null ? BoundExpressionReason.OverloadResolutionFailed : BoundExpressionReason.None;
            return first;
        }

        var parameters = invoke.Parameters;
        var arguments = new BoundArgument[parameters.Length];
        for (var i = 0; i < parameters.Length; i++)
        {
            var parameter = parameters[i];
            arguments[i] = new BoundArgument(new BoundDefaultValueExpression(parameter.Type), parameter.RefKind, Name: null);
        }

        var resolution = OverloadResolver.ResolveOverload(matches, arguments, scope.Compilation, binder: scope, receiver: group.Receiver);
        reason = resolution.Success ? BoundExpressionReason.None :
            resolution.IsAmbiguous ? BoundExpressionReason.Ambiguous : BoundExpressionReason.OverloadResolutionFailed;
        return resolution.Success ? resolution.Method : null;
    }

    internal static string Display(BoundMethodGroupExpression group)
    {
        var method = group.Methods[0];
        var format = SymbolDisplayFormat.MinimallyQualifiedFormat;
        var owner = method.ContainingType?.ToDisplayString(format);
        var name = string.IsNullOrEmpty(owner) ? method.Name : $"{owner}.{method.Name}";
        var parameters = method.Parameters;
        if (parameters.IsEmpty)
            return name;
        var types = parameters.Select(static p => p.Type.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat));
        return $"{name}({string.Join(", ", types)})";
    }

    internal static BoundMethodGroupExpression RequireSignature(Binder scope, BoundMethodGroupExpression group, SyntaxNode syntax)
    {
        scope.Diagnostics.ReportMethodGroupRequiresDelegateType(Display(group), syntax.GetLocation());
        return group.Reason != BoundExpressionReason.None ? group :
            new BoundMethodGroupExpression(group.Receiver, group.Methods, group.MethodGroupType,
                group.DelegateTypeFactory, group.SelectedMethod, BoundExpressionReason.OverloadResolutionFailed);
    }
}
