using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal interface OperatorCandidateServices
{
    IEnumerable<MethodSymbol> Constrained(string name, TypeParameterSymbol operand);
    IEnumerable<MethodSymbol> Extensions(string name, TypeSymbol operand);
    ImmutableArray<MethodSymbol> Accessible(ImmutableArray<MethodSymbol> methods, Location? location);
}

internal struct OperatorCandidateLookup
{
    private MethodSymbol? _first;
    private HashSet<MethodSymbol>? _seen;
    private ImmutableArray<MethodSymbol>.Builder? _members;

    internal static ImmutableArray<MethodSymbol> Find(
        OperatorCandidateServices services, string name, TypeSymbol left, TypeSymbol right, Location? location)
    {
        var lookup = new OperatorCandidateLookup();
        lookup.Collect(services, name, left);
        if (!SymbolEqualityComparer.Default.Equals(left, right))
            lookup.Collect(services, name, right);

        if (lookup._first is not { } first)
            return [];

        return services.Accessible(lookup._members?.ToImmutable() ?? ImmutableArray.Create(first), location);
    }

    private void Collect(OperatorCandidateServices services, string name, TypeSymbol operand)
    {
        if (operand is TypeParameterSymbol parameter)
        {
            foreach (var method in services.Constrained(name, parameter))
                if (IsOperator(method))
                    Add(method);
        }
        else
        {
            // Static interface operators require a constrained type parameter.
            foreach (var member in operand.GetMembers(name))
                if (member is MethodSymbol method && IsOperator(method) && method.ContainingType?.TypeKind != TypeKind.Interface)
                    Add(method);
        }

        foreach (var method in services.Extensions(name, operand))
            if (IsOperator(method) && method.IsStaticExtensionMember)
                Add(method);
    }

    private static bool IsOperator(MethodSymbol method) =>
        method.MethodKind == MethodKind.UserDefinedOperator && method.IsStatic;

    private void Add(MethodSymbol method)
    {
        if (_first is not { } first)
        {
            _first = method;
            return;
        }

        if (ReferenceEquals(first, method))
            return;

        _seen ??= new HashSet<MethodSymbol>(SymbolEqualityComparer.Default) { first };
        if (!_seen.Add(method))
            return;

        _members ??= ImmutableArray.CreateBuilder<MethodSymbol>();
        if (_members.Count == 0)
            _members.Add(first);
        _members.Add(method);
    }
}
