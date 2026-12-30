using System.Linq;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal static class MethodReceiverConstruction
{
    internal static bool TryConstruct(
        MethodSymbol method,
        TypeSymbol receiverType,
        TypeInferenceMatchingServices compilation,
        out MethodSymbol constructed)
    {
        constructed = method;

        if (receiverType.TypeKind == TypeKind.Error)
            return false;

        var methodDefinition = method.OriginalDefinition ?? method;
        if (methodDefinition.ContainingType is not NamedTypeSymbol containingType ||
            !containingType.IsGenericType ||
            containingType.TypeParameters.IsDefaultOrEmpty ||
            containingType.TypeParameters.Length == 0)
        {
            return false;
        }

        NamedTypeSymbol constructedContaining;
        if (receiverType is NamedTypeSymbol receiverNamed &&
            SymbolEqualityComparer.Default.Equals(
                TypeSubstitution.GetDefinitionForSubstitution(receiverNamed),
                TypeSubstitution.GetDefinitionForSubstitution(containingType)))
        {
            constructedContaining = receiverNamed;
        }
        else
        {
            var substitutions = new TypeInferenceBounds();
            if (!TypeInferenceMatcher.TryInferFromTypes(compilation, containingType, receiverType, substitutions, inferenceMethod: null))
                return false;

            var typeArguments = new TypeSymbol[containingType.TypeParameters.Length];
            for (int i = 0; i < containingType.TypeParameters.Length; i++)
            {
                var typeParameter = containingType.TypeParameters[i];
                if (!substitutions.TryGetValue(typeParameter, out var typeArgument))
                    return false;

                typeArguments[i] = OverloadInferenceTypes.NormalizeType(typeArgument);
            }

            if (containingType.Construct(typeArguments) is not NamedTypeSymbol inferredContaining)
                return false;

            constructedContaining = inferredContaining;
        }

        foreach (var candidate in constructedContaining.GetMembers(method.Name).OfType<MethodSymbol>())
        {
            var candidateOriginal = candidate.OriginalDefinition ?? candidate;
            if (SymbolEqualityComparer.Default.Equals(candidateOriginal, methodDefinition))
            {
                constructed = candidate;
                return true;
            }
        }

        return false;
    }

}
