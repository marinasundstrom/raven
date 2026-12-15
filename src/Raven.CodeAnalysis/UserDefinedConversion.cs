using System.Collections.Generic;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal interface UserDefinedConversionServices : StandardConversionServices
{
    IEnumerable<MethodSymbol> Extensions(TypeSymbol source, TypeSymbol destination);

    bool MatchesUnionCase(TypeSymbol source, TypeSymbol parameter);
}

internal struct UserDefinedConversion
{
    private MethodSymbol? _first;
    private ImmutableArray<MethodSymbol>.Builder? _candidates;

    internal static Conversion Classify(UserDefinedConversionServices host, TypeSymbol source,
        TypeSymbol destination, bool isChecked)
    {
        var from = Owner(source);
        var to = Owner(destination);
        if (source.TypeKind == TypeKind.Null || (from is null && to is null))
            return Conversion.None;

        var lookup = new UserDefinedConversion();
        if (from is not null)
            lookup.Collect(host, source, destination, from, isChecked);
        if (to is not null && !source.MetadataIdentityEquals(destination))
            lookup.Collect(host, source, destination, to, isChecked);

        foreach (var extension in host.Extensions(source, destination))
            lookup.Consider(host, source, destination, extension, isChecked);

        if (lookup.Best(host, source, destination) is not { } best)
            return Conversion.None;
        return new Conversion(isImplicit: best.Name == "op_Implicit", isUserDefined: true, methodSymbol: best);
    }

    // Only member discovery strips reference annotations.
    private static NamedTypeSymbol? Owner(TypeSymbol type) =>
        (type is NullableTypeSymbol { UnderlyingType.IsReferenceType: true } nullable
            ? nullable.UnderlyingType : type) as NamedTypeSymbol;

    private void Collect(UserDefinedConversionServices host, TypeSymbol source, TypeSymbol destination,
        NamedTypeSymbol owner, bool isChecked)
    {
        foreach (var member in owner.GetMembers())
        {
            if (member is MethodSymbol method)
                Consider(host, source, destination, method, isChecked);
        }
    }

    private void Consider(UserDefinedConversionServices host, TypeSymbol source, TypeSymbol destination,
        MethodSymbol candidate, bool isChecked)
    {
        if (candidate.MethodKind != MethodKind.Conversion ||
            (candidate.Name is not ("op_Implicit" or "op_Explicit") &&
                !(isChecked && candidate.Name == "op_CheckedExplicit")) || candidate.Parameters.Length != 1)
            return;

        var method = isChecked && candidate.Name == "op_Explicit" ? CheckedPair(candidate) : candidate;
        var parameter = method.Parameters[0].Type;
        if (IsOpen(parameter) || IsOpen(method.ReturnType) || !SatisfiesConstraints(method))
            return;

        if (!host.ClassifyStandard(source, parameter).IsImplicit && !host.MatchesUnionCase(source, parameter))
            return;
        if (host.ClassifyStandard(method.ReturnType, destination).IsImplicit)
            Add(method);
    }

    private static MethodSymbol CheckedPair(MethodSymbol candidate)
    {
        if (candidate.ContainingType is not NamedTypeSymbol owner)
            return candidate;

        foreach (var member in owner.GetMembers("op_CheckedExplicit"))
        {
            if (member is MethodSymbol { MethodKind: MethodKind.Conversion } method &&
                method.Parameters.Length == 1 &&
                SymbolEqualityComparer.Default.Equals(method.Parameters[0].Type, candidate.Parameters[0].Type) &&
                SymbolEqualityComparer.Default.Equals(method.ReturnType, candidate.ReturnType))
                return method;
        }
        return candidate;
    }

    private static bool IsOpen(TypeSymbol input)
    {
        var type = input.GetNonNullableType();
        if (type is ArrayTypeSymbol array)
            return IsOpen(array.ElementType);
        if (type is NamedTypeSymbol named && !named.TypeArguments.IsDefaultOrEmpty)
        {
            foreach (var argument in named.TypeArguments)
            {
                if (IsOpen(argument))
                    return true;
            }
        }
        return type is TypeParameterSymbol;
    }

    private static bool SatisfiesConstraints(MethodSymbol method)
    {
        var definition = method.OriginalDefinition ?? method;
        if (!definition.TypeParameters.IsDefaultOrEmpty && !ValidArguments(definition.TypeParameters, method.TypeArguments))
            return false;
        if (method.ContainingType is not NamedTypeSymbol owner)
            return true;
        var container = owner.ConstructedFrom as NamedTypeSymbol ?? owner;
        return container.TypeParameters.IsDefaultOrEmpty || ValidArguments(container.TypeParameters, owner.TypeArguments);
    }

    private static bool ValidArguments(ImmutableArray<TypeParameterSymbol> parameters, ImmutableArray<TypeSymbol> arguments)
    {
        if (arguments.IsDefaultOrEmpty || arguments.Length != parameters.Length)
            return false;
        for (var i = 0; i < parameters.Length; i++)
        {
            var argument = arguments[i];
            if (argument is TypeParameterSymbol || !argument.SatisfiesConstraints(parameters[i]))
                return false;
        }
        return true;
    }

    // Keep a single result inline. An implicit candidate supersedes the entire explicit set.
    private void Add(MethodSymbol method)
    {
        if (_first is not { } first)
        {
            _first = method;
            return;
        }
        if ((first.Name == "op_Implicit") != (method.Name == "op_Implicit"))
        {
            if (method.Name == "op_Implicit")
            {
                _first = method;
                _candidates = null;
            }
            return;
        }
        if (_candidates is { } existing)
        {
            foreach (var other in existing)
            {
                if (SymbolEqualityComparer.Default.Equals(other, method))
                    return;
            }
            existing.Add(method);
        }
        else if (!SymbolEqualityComparer.Default.Equals(first, method))
        {
            var members = ImmutableArray.CreateBuilder<MethodSymbol>();
            members.Add(first);
            members.Add(method);
            _candidates = members;
        }
    }

    private readonly MethodSymbol? Best(StandardConversionServices host, TypeSymbol source, TypeSymbol destination)
    {
        if (_candidates is not { } candidates)
            return _first;
        foreach (var candidate in candidates)
        {
            var wins = true;
            foreach (var other in candidates)
            {
                if (!ReferenceEquals(candidate, other) && !Better(host, candidate, other, source, destination))
                {
                    wins = false;
                    break;
                }
            }
            if (wins)
                return candidate;
        }
        return null;
    }

    private static bool Better(StandardConversionServices host, MethodSymbol candidate, MethodSymbol other,
        TypeSymbol source, TypeSymbol destination)
    {
        var input = Compare(host, candidate.Parameters[0].Type, other.Parameters[0].Type, source, false);
        if (input > 0)
            return false;
        var output = Compare(host, candidate.ReturnType, other.ReturnType, destination, true);
        return output <= 0 && (input < 0 || output < 0);
    }

    private static int Compare(StandardConversionServices host, TypeSymbol candidate, TypeSymbol other,
        TypeSymbol endpoint, bool isResult)
    {
        var comparer = SymbolEqualityComparer.Default;
        if (comparer.Equals(candidate, other))
            return 0;
        if (comparer.Equals(candidate, endpoint))
            return -1;
        if (comparer.Equals(other, endpoint))
            return 1;

        var forward = host.ClassifyStandard(candidate, other).IsImplicit;
        var reverse = host.ClassifyStandard(other, candidate).IsImplicit;
        if (forward == reverse)
            return 0;
        return forward != isResult ? -1 : 1;
    }
}
