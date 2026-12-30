using System;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

public partial class SemanticModel
{
    private static bool IsUsefulAvailableExpressionType(TypeSymbol? type)
        => type is not null &&
           type.TypeKind != TypeKind.Error &&
           !ContainsTypeParameter(type);

    private static TypeSymbol? GetInvocationReturnType(MethodSymbol method)
        => method.MethodKind == MethodKind.Constructor
            ? method.ContainingType
            : NullableMetadataFacts.GetReturnType(method);

    private static TypeSymbol? GetAvailablePipeInvocationReturnType(MethodSymbol method, TypeSymbol receiverType)
    {
        var returnType = NullableMetadataFacts.GetReturnType(method);
        if (returnType is null || returnType.ContainsErrorType())
            return returnType;

        var parameters = method.Parameters;
        if (parameters.Length > 0 &&
            TryInferExtensionReceiverSubstitutions(parameters[0].Type, receiverType, out var substitutions))
        {
            return SubstituteTypeParameters(returnType, substitutions);
        }

        return returnType;
    }

    private bool TryGetBestAvailableInvocationReturnType(
        InvocationExpressionSyntax invocation,
        ImmutableArray<MethodSymbol> invocationCandidates,
        [System.Diagnostics.CodeAnalysis.NotNullWhen(true)] out TypeSymbol? returnType)
    {
        returnType = null;

        if (invocationCandidates.IsDefaultOrEmpty)
            return false;

        var argumentTypes = GetAvailableArgumentTypes(invocation);
        if (argumentTypes is null)
            return false;

        var ambiguous = false;
        var bestScore = int.MinValue;
        foreach (var candidate in invocationCandidates)
        {
            if (!TryScoreAvailableInvocationCandidate(candidate, invocation, argumentTypes, out var score))
                continue;

            var candidateReturnType = GetInvocationReturnType(candidate);
            if (!IsUsefulAvailableExpressionType(candidateReturnType))
            {
                // An unresolved return type is still an overload candidate. Dropping it
                // can make a concrete but less suitable overload appear authoritative.
                returnType = null;
                return false;
            }

            if (score > bestScore)
            {
                returnType = candidateReturnType;
                bestScore = score;
                ambiguous = false;
                continue;
            }

            if (score == bestScore &&
                !HaveEquivalentAvailableTypeShape(returnType, candidateReturnType))
            {
                ambiguous = true;
            }
        }

        if (ambiguous)
            returnType = null;
        return returnType is not null;
    }

    private static bool TryGetCommonAvailableInvocationReturnType(
        ImmutableArray<MethodSymbol> invocationCandidates,
        out TypeSymbol? returnType)
    {
        returnType = null;

        foreach (var candidate in invocationCandidates)
        {
            var candidateReturnType = GetInvocationReturnType(candidate);

            if (!IsUsefulAvailableExpressionType(candidateReturnType))
            {
                // An unresolved return type is still an overload candidate. Dropping it
                // can make a concrete but less suitable overload appear authoritative.
                returnType = null;
                return false;
            }

            if (returnType is null)
            {
                returnType = candidateReturnType;
                continue;
            }

            if (!HaveEquivalentAvailableTypeShape(returnType, candidateReturnType))
            {
                returnType = null;
                return false;
            }
        }

        return returnType is not null;
    }

    private static bool HaveEquivalentAvailableTypeShape(TypeSymbol? left, TypeSymbol? right)
    {
        if (left is null || right is null)
            return left is null && right is null;

        if (SymbolEqualityComparer.Default.Equals(left, right))
            return true;

        if (left.SpecialType != SpecialType.None || right.SpecialType != SpecialType.None)
            return left.SpecialType == right.SpecialType;

        if (left is NamedTypeSymbol leftNamed && right is NamedTypeSymbol rightNamed)
        {
            if (!string.Equals(leftNamed.MetadataName, rightNamed.MetadataName, StringComparison.Ordinal) ||
                leftNamed.Arity != rightNamed.Arity ||
                !SymbolEqualityComparer.Default.Equals(leftNamed.ContainingNamespace, rightNamed.ContainingNamespace) ||
                !SymbolEqualityComparer.Default.Equals(leftNamed.ContainingType, rightNamed.ContainingType) ||
                leftNamed.TypeArguments.Length != rightNamed.TypeArguments.Length)
            {
                return false;
            }

            for (var i = 0; i < leftNamed.TypeArguments.Length; i++)
            {
                if (!HaveEquivalentAvailableTypeShape(leftNamed.TypeArguments[i], rightNamed.TypeArguments[i]))
                    return false;
            }

            return true;
        }

        return string.Equals(left.ToDisplayString(), right.ToDisplayString(), StringComparison.Ordinal);
    }

    private static bool ContainsTypeParameter(TypeSymbol? type)
    {
        if (type is null)
            return false;

        if (type is TypeParameterSymbol)
            return true;

        if (type is NullableTypeSymbol nullableType)
            return ContainsTypeParameter(nullableType.UnderlyingType);

        if (type is ArrayTypeSymbol arrayType)
            return ContainsTypeParameter(arrayType.ElementType);

        if (type is NamedTypeSymbol namedType)
        {
            var typeArguments = TypeSubstitution.GetShallowTypeArguments(namedType);
            return !typeArguments.IsDefaultOrEmpty && typeArguments.Any(ContainsTypeParameter);
        }

        return false;
    }
}
