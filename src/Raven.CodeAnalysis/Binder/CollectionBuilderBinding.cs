using System.Collections.Generic;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface CollectionBuilderServices : CollectionExpressionServices
{
    CollectionFactory? FindBuilder(NamedTypeSymbol target);
    MethodSymbol ConstructFactory(MethodSymbol method, ImmutableArray<TypeSymbol> arguments);
    ImmutableArray<MethodSymbol> DistinctFactories(ImmutableArray<MethodSymbol> methods);
    MethodSymbol? ResolveFactory(ImmutableArray<MethodSymbol> methods, BoundArgument[] arguments, SyntaxNode syntax);
    MethodSymbol? InferFactory(MethodSymbol method, BoundArgument[] arguments);
    TypeSymbol? ParamsItem(TypeSymbol type);
    int? ArgumentCost(TypeSymbol source, TypeSymbol target);
    int? ReturnCost(TypeSymbol source, TypeSymbol target);
    BoundExpression? InvokeFactory(MethodSymbol method, BoundArgument[] arguments, NamedTypeSymbol target, SyntaxNode syntax);
}

internal static class CollectionBuilderBinding
{
    internal static BoundExpression? Build(CollectionBuilderServices services, SyntaxNode syntax, TypeSymbol target,
        CollectionTarget? selected, IReadOnlyList<BoundExpression> elements, IReadOnlyList<SyntaxNode> nodes)
    {
        if (target is not NamedTypeSymbol named)
            return null;

        // A union probe already inspected this exact type, including a possible miss.
        var factory = selected is { } choice && ReferenceEquals(choice.Type, named)
            ? choice.Factory : services.FindBuilder(named);
        if (factory is not { } found)
            return null;

        var members = found.Builder.GetMembers(found.Method);
        ImmutableArray<MethodSymbol>.Builder? methods = null;
        foreach (var member in members)
        {
            if (member is not MethodSymbol { IsStatic: true } method || !services.CanAccessProviderMember(method))
                continue;
            methods ??= ImmutableArray.CreateBuilder<MethodSymbol>(members.Length);
            methods.Add(method);
        }
        return methods is null ? null : Bind(services, syntax, named, methods.DrainToImmutable(), elements, nodes);
    }

    internal static BoundExpression? Bind(CollectionBuilderServices services, SyntaxNode syntax, NamedTypeSymbol target,
        ImmutableArray<MethodSymbol> methods, IReadOnlyList<BoundExpression> elements, IReadOnlyList<SyntaxNode> nodes)
    {
        if (methods.IsDefaultOrEmpty)
            return null;

        var candidates = Specialize(services, methods, target);
        var item = ElementType(target);
        for (var i = 0; i < elements.Count; i++)
        {
            if (elements[i] is BoundSpreadElement)
                return item is null ? null : BindSpan(services, syntax, target, candidates, item, elements, nodes, null);
        }

        var arguments = new BoundArgument[elements.Count];
        for (var i = 0; i < arguments.Length; i++)
        {
            var element = elements[i];
            if (item is not null && element.Type is not null)
                element = services.ConvertItem(element, item, nodes[i], null);
            arguments[i] = new BoundArgument(element, RefKind.None, null, nodes[i]);
        }

        var method = services.ResolveFactory(candidates, arguments, syntax) ?? Fallback(services, candidates, arguments, target);
        if (method is not null)
            return services.InvokeFactory(method, arguments, target, syntax);
        if (item is null)
            return null;

        foreach (var argument in arguments)
        {
            if (argument.Type is not { } source || services.ArgumentCost(source, item) is null)
                return null;
        }
        return BindSpan(services, syntax, target, candidates, item, elements, nodes, arguments);
    }

    internal static TypeSymbol? ElementType(NamedTypeSymbol target)
        => target.Arity == 1 && target.TypeArguments is { Length: 1 } arguments ? arguments[0] : null;

    private static ImmutableArray<MethodSymbol> Specialize(CollectionBuilderServices services,
        ImmutableArray<MethodSymbol> methods, NamedTypeSymbol target)
    {
        var arguments = target.TypeArguments;
        if (arguments.IsDefaultOrEmpty)
            return methods;

        var name = (target.OriginalDefinition ?? target).ToFullyQualifiedMetadataName();
        var result = ImmutableArray.CreateBuilder<MethodSymbol>(methods.Length);
        foreach (var method in methods)
        {
            if (method.TypeParameters.Length == arguments.Length && method.ReturnType is NamedTypeSymbol returned &&
                (returned.OriginalDefinition ?? returned).ToFullyQualifiedMetadataName() == name)
                result.Add(services.ConstructFactory(method, arguments));
            else
                result.Add(method);
        }
        return services.DistinctFactories(result.MoveToImmutable());
    }

    // Spreads require a single span argument. Ordinary calls reach this path only
    // after overload resolution and fallback have rejected individual arguments.
    private static BoundExpression? BindSpan(CollectionBuilderServices services, SyntaxNode syntax,
        NamedTypeSymbol target, ImmutableArray<MethodSymbol> candidates, TypeSymbol item,
        IReadOnlyList<BoundExpression> elements, IReadOnlyList<SyntaxNode> nodes, BoundArgument[]? ordinary)
    {
        var matches = ImmutableArray.CreateBuilder<MethodSymbol>(candidates.Length);
        foreach (var candidate in candidates)
        {
            var parameters = candidate.Parameters;
            if (parameters.Length != 1 || parameters[0].Type is not NamedTypeSymbol { Name: "ReadOnlySpan" } span ||
                services.SpanItem(span) is not { } spanItem || !SymbolEqualityComparer.Default.Equals(spanItem, item))
                continue;
            if (ordinary is null && !SymbolEqualityComparer.Default.Equals(candidate.ReturnType, target))
                continue;
            matches.Add(candidate);
        }
        if (matches.Count == 0)
            return null;

        var converted = ImmutableArray.CreateBuilder<BoundExpression>(elements.Count);
        for (var i = 0; i < elements.Count; i++)
        {
            if (ordinary is not null)
                converted.Add(ordinary[i].Expression);
            else if (elements[i] is BoundSpreadElement spread)
            {
                if (spread.Expression.Type is { } source)
                    services.ValidateSpread(CollectionElementInference.Spread(services, source).Element, item, nodes[i]);
                converted.Add(spread);
            }
            else
                converted.Add(services.ConvertItem(elements[i], item, nodes[i], nodes[i]));
        }

        var collection = new BoundCollectionExpression(matches[0].Parameters[0].Type, converted.MoveToImmutable());
        BoundArgument[] arguments = [new BoundArgument(collection, RefKind.None, null, syntax)];
        var method = services.ResolveFactory(matches.DrainToImmutable(), arguments, syntax);
        return method is null ? null : services.InvokeFactory(method, arguments, target, syntax);
    }

    internal static MethodSymbol? Fallback(CollectionBuilderServices services, ImmutableArray<MethodSymbol> candidates,
        BoundArgument[] arguments, NamedTypeSymbol target)
    {
        MethodSymbol? best = null;
        var bestScore = int.MaxValue;
        foreach (var candidate in candidates)
        {
            if (services.InferFactory(candidate, arguments) is not { } method ||
                Score(services, method, arguments, target) is not int score || score >= bestScore)
                continue;
            best = method;
            bestScore = score;
        }
        return best;
    }

    private static int? Score(CollectionBuilderServices services, MethodSymbol method, BoundArgument[] arguments,
        NamedTypeSymbol target)
    {
        var parameters = method.Parameters;
        if (!OverloadArgumentMapper.TryMapArguments(parameters, arguments, false, out var mapped, out var expanded, out var collector))
            return null;

        var score = 0;
        for (var i = 0; i < parameters.Length; i++)
        {
            if (mapped[i] is { } argument)
            {
                if (Cost(services, argument, parameters[i].Type) is not int cost)
                    return null;
                score += cost;
            }
            else if (i == collector)
            {
                if (services.ParamsItem(parameters[i].Type) is not { } item)
                    return null;
                foreach (var element in expanded)
                {
                    if (Cost(services, element, item) is not int cost)
                        return null;
                    score += cost;
                }
            }
        }

        if (services.ReturnCost(method.ReturnType, target) is not int resultCost)
            return null;
        score += 2 * resultCost;
        if (collector >= 0)
            score--;
        if (parameters.Length == 1 && parameters[0].Type is NamedTypeSymbol { Name: "ReadOnlySpan" })
            score += 3;
        return score;
    }

    private static int? Cost(CollectionBuilderServices services, BoundArgument argument, TypeSymbol target)
        => !argument.IsSpread && argument.Type is { } source ? services.ArgumentCost(source, target) : null;
}
