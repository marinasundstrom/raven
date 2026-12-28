using System.Collections.Generic;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface LambdaCandidateServices
{
    NamedTypeSymbol? NominalTarget(NamedTypeSymbol type);
    bool Unify(TypeSymbol pattern, TypeSymbol receiver, Dictionary<TypeParameterSymbol, TypeSymbol> substitutions);
    TypeSymbol Substitute(TypeSymbol type, Dictionary<TypeParameterSymbol, TypeSymbol> substitutions);
}

internal static class LambdaCandidates
{
    internal static ParameterSymbol? Parameter(MethodSymbol method, int index, bool implicitExtension)
    {
        if (implicitExtension && method.IsExtensionMethod)
            index++;
        var parameters = method.Parameters;
        return index >= 0 && index < parameters.Length ? parameters[index] : null;
    }

    internal static ImmutableArray<MethodSymbol> Filter(LambdaCandidateServices host, ImmutableArray<MethodSymbol> methods,
        int index, ExpressionSyntax expression, bool implicitExtension, int argumentCount)
    {
        if (methods.IsDefaultOrEmpty || expression is not FunctionExpressionSyntax lambda)
            return methods;

        var arity = lambda switch
        {
            SimpleFunctionExpressionSyntax => 1,
            ParenthesizedFunctionExpressionSyntax group => group.ParameterList.Parameters.Count,
            _ => 0
        };

        // Keep the original array when every candidate survives.
        ImmutableArray<MethodSymbol>.Builder? kept = null;
        for (var i = 0; i < methods.Length; i++)
        {
            var method = methods[i];
            var count = implicitExtension && method.IsExtensionMethod ? argumentCount + 1 : argumentCount;
            if (OverloadArgumentMapper.SupportsArgumentCount(method.Parameters, count) &&
                Parameter(method, index, implicitExtension) is { } parameter && Accepts(host, parameter.Type, arity))
            {
                kept?.Add(method);
            }
            else if (kept is null)
            {
                kept = ImmutableArray.CreateBuilder<MethodSymbol>(methods.Length - 1);
                kept.AddRange(methods, i);
            }
        }
        return kept?.ToImmutable() ?? methods;
    }

    private static bool Accepts(LambdaCandidateServices host, TypeSymbol type, int arity)
    {
        var input = type is NullableTypeSymbol nullable ? nullable.UnderlyingType : type;
        // An open parameter can become a delegate after substitution.
        return input is TypeParameterSymbol || Target(host, input)?.GetDelegateInvokeMethod()?.Parameters.Length == arity;
    }

    private static NamedTypeSymbol? Target(LambdaCandidateServices host, TypeSymbol type)
    {
        if (type is not NamedTypeSymbol named)
            return null;
        if (named.TypeKind == TypeKind.Delegate)
            return named;
        return ExpressionTreeTypes.TryGetDelegateType(named, out var inner) ? inner : host.NominalTarget(named);
    }

    internal static ImmutableArray<NamedTypeSymbol> Collect(LambdaCandidateServices host, ImmutableArray<MethodSymbol> methods,
        int index, bool implicitExtension, TypeSymbol? receiver, bool pipe, Dictionary<TypeParameterSymbol, TypeSymbol>? inferred,
        ImmutableArray<NamedTypeSymbol> existing)
    {
        if (methods.IsDefaultOrEmpty)
            return [];

        ImmutableArray<NamedTypeSymbol>.Builder? targets = null;
        foreach (var method in methods)
        {
            if (Parameter(method, index, implicitExtension) is not { } parameter)
                continue;
            var input = parameter.Type is NullableTypeSymbol nullable ? nullable.UnderlyingType : parameter.Type;
            if (Target(host, input) is not { } target)
                continue;
            if (inferred is { Count: > 0 })
                target = Substitute(host, target, inferred);
            if (receiver is not null && Infer(host, method, receiver, implicitExtension, pipe) is { } substitutions)
                target = Substitute(host, target, substitutions);
            if (targets is null)
            {
                if (existing.Contains(target, SymbolEqualityComparer.Default))
                    continue;
                targets = existing.ToBuilder();
            }
            else if (targets.IndexOf(target, 0, targets.Count, SymbolEqualityComparer.Default) >= 0)
                continue;
            targets.Add(target);
        }
        return targets?.ToImmutable() ?? existing;
    }

    private static NamedTypeSymbol Substitute(LambdaCandidateServices host, NamedTypeSymbol target,
        Dictionary<TypeParameterSymbol, TypeSymbol> substitutions) =>
        host.Substitute(target, substitutions) is NamedTypeSymbol { TypeKind: TypeKind.Delegate } result ? result : target;

    private static Dictionary<TypeParameterSymbol, TypeSymbol>? Infer(LambdaCandidateServices host, MethodSymbol method,
        TypeSymbol receiver, bool implicitExtension, bool pipe)
    {
        if (!method.IsExtensionMethod && method.ContainingType is NamedTypeSymbol owner &&
            !TypeSubstitution.GetShallowTypeArguments(owner).IsDefaultOrEmpty)
        {
            var map = new Dictionary<TypeParameterSymbol, TypeSymbol>(SymbolEqualityComparer.Default);
            return host.Unify(owner, receiver, map) ? map : null;
        }

        if (!(method.IsExtensionMethod ? implicitExtension : pipe) || method.TypeParameters.IsDefaultOrEmpty || method.Parameters.IsDefaultOrEmpty)
            return null;

        var substitutions = new Dictionary<TypeParameterSymbol, TypeSymbol>(SymbolEqualityComparer.Default);
        Match(method.Parameters[0].Type, receiver, substitutions, method);
        return substitutions.Count == 0 ? null : substitutions;
    }

    // Infer only the method parameters fixed by the receiver. The lambda may still supply TResult.
    private static void Match(TypeSymbol pattern, TypeSymbol argument,
        Dictionary<TypeParameterSymbol, TypeSymbol> substitutions, MethodSymbol method)
    {
        if (argument.TypeKind == TypeKind.Error)
            return;

        switch (pattern)
        {
            case TypeParameterSymbol parameter when parameter.Ordinal >= 0 && parameter.Ordinal < method.TypeParameters.Length:
                var canonical = method.TypeParameters[parameter.Ordinal];
                if (canonical.Name == parameter.Name || SymbolEqualityComparer.Default.Equals(canonical, parameter))
                    substitutions.TryAdd(canonical, argument);
                break;
            case ArrayTypeSymbol array when argument is ArrayTypeSymbol actual:
                Match(array.ElementType, actual.ElementType, substitutions, method);
                break;
            case NamedTypeSymbol named when argument is NamedTypeSymbol source:
                var parameters = TypeSubstitution.GetShallowTypeArguments(named);
                if (parameters.IsDefaultOrEmpty)
                    return;
                var definition = TypeSubstitution.GetDefinitionForSubstitution(named);
                if (MatchNamed(definition, parameters, source, substitutions, method))
                    return;
                foreach (var contract in source.AllInterfaces)
                    if (MatchNamed(definition, parameters, contract, substitutions, method))
                        return;
                for (var parent = source.BaseType; parent is not null; parent = parent.BaseType)
                    if (MatchNamed(definition, parameters, parent, substitutions, method))
                        return;
                break;
        }
    }

    private static bool MatchNamed(NamedTypeSymbol definition, ImmutableArray<TypeSymbol> parameters, NamedTypeSymbol candidate,
        Dictionary<TypeParameterSymbol, TypeSymbol> substitutions, MethodSymbol method)
    {
        if (!SymbolEqualityComparer.Default.Equals(definition, TypeSubstitution.GetDefinitionForSubstitution(candidate)))
            return false;
        var arguments = TypeSubstitution.GetShallowTypeArguments(candidate);
        if (parameters.Length != arguments.Length)
            return false;
        for (var i = 0; i < parameters.Length; i++)
            Match(parameters[i], arguments[i], substitutions, method);
        return true;
    }
}
