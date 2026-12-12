using System;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal static class UnionPatternTargets
{
    // Carrier identity is definition-based. Reachability still compares complete types.
    internal static bool SameCarrier(TypeSymbol left, TypeSymbol right)
    {
        if (ReferenceEquals(left, right))
            return true;

        if (left is not NamedTypeSymbol leftNamed || right is not NamedTypeSymbol rightNamed)
            return false;

        leftNamed = leftNamed.OriginalDefinition as NamedTypeSymbol ?? leftNamed;
        rightNamed = rightNamed.OriginalDefinition as NamedTypeSymbol ?? rightNamed;

        if (ReferenceEquals(leftNamed, rightNamed))
            return true;

        if (!string.Equals(leftNamed.Name, rightNamed.Name, StringComparison.Ordinal))
            return false;

        if (leftNamed.TypeParameters.Length != rightNamed.TypeParameters.Length)
            return false;

        var leftNs = leftNamed.ContainingNamespace;
        var rightNs = rightNamed.ContainingNamespace;
        return ReferenceEquals(leftNs, rightNs) ||
            string.Equals(leftNs?.ToDisplayString(), rightNs?.ToDisplayString(), StringComparison.Ordinal);
    }

    internal static bool SameMember(TypeSymbol left, TypeSymbol right)
    {
        if (SymbolEqualityComparer.Default.Equals(left, right))
            return true;

        var leftPlain = left.GetNonNullableType();
        var rightPlain = right.GetNonNullableType();
        if (leftPlain.MetadataIdentityEquals(rightPlain))
            return true;

        return MatchesOpenDefinition(leftPlain, rightPlain);
    }

    // An unprojected signature may stand for a constructed member. Two closed
    // alternatives such as List<int> and List<string> must remain distinct.
    internal static bool MatchesOpenDefinition(TypeSymbol left, TypeSymbol right)
    {
        if (left is not NamedTypeSymbol a || right is not NamedTypeSymbol b ||
            a.OriginalDefinition is not { } aDefinition || b.OriginalDefinition is not { } bDefinition)
            return false;

        return (ReferenceEquals(a, aDefinition) || ReferenceEquals(b, bDefinition) ||
            HasTypeParameter(a) || HasTypeParameter(b)) && aDefinition.MetadataIdentityEquals(bDefinition);
    }

    private static bool HasTypeParameter(NamedTypeSymbol type)
    {
        foreach (var argument in type.TypeArguments)
        {
            if (argument is TypeParameterSymbol)
                return true;
        }

        return false;
    }

    internal static bool MatchesDeclaration(TypeSymbol memberType, TypeSymbol declaredType)
    {
        if (SameMember(memberType, declaredType))
            return true;

        var memberContentType = UnionContentNullability.GetNonNullContentType(memberType, out _);
        var declaredContentType = UnionContentNullability.GetNonNullContentType(declaredType, out _);

        return SameMember(memberContentType, declaredContentType);
    }

    internal static bool MatchesConstant(TypeSymbol memberType, TypeSymbol patternType)
    {
        var memberContentType = UnionContentNullability.GetNonNullContentType(memberType, out var memberMayBeNull);
        var patternContentType = UnionContentNullability.GetNonNullContentType(patternType, out _);

        if (patternContentType.TypeKind == TypeKind.Null)
            return memberMayBeNull || memberContentType.TypeKind == TypeKind.Null;

        return SameMember(memberContentType, patternContentType);
    }

    internal static bool IsContainingCase(Symbol? containing, TypeSymbol? inputType, string caseName)
    {
        if (inputType is null)
            return false;

        var input = inputType.GetNonNullableType();
        var inputUnion = input.TryGetUnion() ?? input.TryGetUnionCase()?.Union;
        if (inputUnion is null)
            return false;

        var owner = containing as NamedTypeSymbol ?? containing?.ContainingType;
        var ownerUnion = owner.TryGetUnion() ?? owner.TryGetUnionCase()?.Union;
        if (ownerUnion is null || !SameMember(inputUnion, ownerUnion))
            return false;

        foreach (var item in inputUnion.DeclaredCaseTypes)
        {
            if (item.Name == caseName)
                return true;
        }
        return false;
    }

    internal static int? GetTypeArgumentCount(TypeSyntax syntax) => syntax switch
    {
        GenericNameSyntax generic => generic.TypeArgumentList.Arguments.Count,
        QualifiedNameSyntax { Right: GenericNameSyntax generic } => generic.TypeArgumentList.Arguments.Count,
        _ => null
    };
}
