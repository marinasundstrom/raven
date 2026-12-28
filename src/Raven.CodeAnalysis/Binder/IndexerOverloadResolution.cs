using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface IndexerOverloadServices
{
    // Each resolution owns a fresh list. Only append extensions after instance lookup fails.
    List<PropertySymbol> InstanceCandidates(TypeSymbol type, bool setter, bool getter);
    void AppendExtensions(List<PropertySymbol> candidates, TypeSymbol type, bool setter, bool getter);
    bool AcceptsArray(TypeSymbol type, BoundExpression argument);
    BoundExpression? ConvertArgument(BoundExpression argument, TypeSymbol type, ExpressionSyntax syntax,
        bool expanded, out bool identity);
    void Ambiguous(PropertySymbol first, PropertySymbol second, bool setter, SeparatedSyntaxList<ArgumentSyntax> syntax);
}

internal static class IndexerOverloadResolution
{
    internal static IndexerResolution Resolve(IndexerOverloadServices services, TypeSymbol type, BoundExpression[] arguments,
        SeparatedSyntaxList<ArgumentSyntax> syntax, bool setter, bool getter)
    {
        var candidates = services.InstanceCandidates(type, setter, getter);
        var instance = Select(services, type, arguments, syntax, setter, candidates, 0, extensions: false);
        if (instance.Indexer is not null || instance.Ambiguous)
            return instance;

        var start = candidates.Count;
        services.AppendExtensions(candidates, type, setter, getter);
        return start == candidates.Count ? instance :
            Select(services, type, arguments, syntax, setter, candidates, start, extensions: true);
    }

    private static IndexerResolution Select(IndexerOverloadServices services, TypeSymbol type, BoundExpression[] arguments,
        SeparatedSyntaxList<ArgumentSyntax> syntax, bool setter, List<PropertySymbol> candidates, int start, bool extensions)
    {
        PropertySymbol? best = null;
        PropertySymbol? tied = null;
        var selected = arguments;
        var bestExpanded = false;
        var bestCost = 0;

        for (var index = start; index < candidates.Count; index++)
        {
            var candidate = candidates[index];
            var parameters = candidate.Parameters;
            var count = parameters.Length;
            var variadic = count > 0 && parameters[^1].IsVarParams;
            if (count != arguments.Length && (!variadic || arguments.Length < count - 1))
                continue;
            var expanded = variadic && (count != arguments.Length ||
                !services.AcceptsArray(parameters[^1].Type, arguments[^1]));
            var fixedCount = expanded ? count - 1 : count;
            var converted = new BoundExpression[count];
            var cost = 0;
            var valid = true;
            var i = 0;
            for (; i < fixedCount; i++)
            {
                if (services.ConvertArgument(arguments[i], parameters[i].Type, syntax[i].Expression, false,
                    out var identity) is not { } value)
                {
                    valid = false;
                    break;
                }
                converted[i] = value;
                if (!identity)
                    cost++;
            }
            if (!valid)
                continue;
            if (expanded)
            {
                var parameter = parameters[fixedCount];
                if (parameter.Type is not ArrayTypeSymbol array)
                    continue;
                var elements = new BoundExpression[arguments.Length - fixedCount];
                for (; i < arguments.Length; i++)
                {
                    if (services.ConvertArgument(arguments[i], array.ElementType, syntax[i].Expression, true,
                        out var exact) is not { } element)
                    {
                        valid = false;
                        break;
                    }
                    elements[i - fixedCount] = element;
                    if (!exact)
                        cost++;
                }
                if (!valid)
                    continue;
                converted[fixedCount] = new BoundCollectionExpression(array, elements, parameter);
            }

            // Normal form always wins over expansion, regardless of the argument count.
            if (best is null || !expanded && bestExpanded || expanded == bestExpanded && cost < bestCost)
            {
                best = candidate;
                selected = converted;
                bestExpanded = expanded;
                bestCost = cost;
                tied = null;
            }
            else if (expanded == bestExpanded && cost == bestCost && tied is null &&
                (extensions || type.TypeKind is TypeKind.Interface or TypeKind.TypeParameter &&
                    UnrelatedInterfaces(best, candidate)))
            {
                tied = candidate;
            }
        }
        if (tied is not null && best is not null)
        {
            services.Ambiguous(best, tied, setter, syntax);
            return new IndexerResolution(null, arguments, null, null, true);
        }
        return new IndexerResolution(best, selected, null, null, false, best is null ? candidates : null);
    }

    private static bool UnrelatedInterfaces(PropertySymbol first, PropertySymbol second)
    {
        if (first.ContainingType is not { TypeKind: TypeKind.Interface } left ||
            second.ContainingType is not { TypeKind: TypeKind.Interface } right)
            return false;
        var comparer = SymbolEqualityComparer.Default;
        return !comparer.Equals(left, right) && !left.AllInterfaces.Contains(right, comparer) &&
            !right.AllInterfaces.Contains(left, comparer);
    }
}
