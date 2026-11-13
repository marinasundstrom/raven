using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal static class OverloadSignatureComparison
{
    internal static bool HaveEquivalentParameterTypes(
        ImmutableArray<ParameterSymbol> left,
        ImmutableArray<ParameterSymbol> right,
        SymbolEqualityComparer? comparer = null)
    {
        comparer ??= SymbolEqualityComparer.Default;
        if (left.Length != right.Length)
            return false;

        for (var i = 0; i < left.Length; i++)
        {
            if (left[i].RefKind != right[i].RefKind ||
                !comparer.Equals(left[i].Type, right[i].Type))
            {
                return false;
            }
        }

        return true;
    }

    internal static int CompareGenericParameterSpecificity(MethodSymbol candidate, MethodSymbol current)
    {
        var candidateParameters = candidate.OriginalDefinition!.Parameters;
        var currentParameters = current.OriginalDefinition!.Parameters;
        var candidateBetter = false;
        var currentBetter = false;
        for (var i = 0; i < candidateParameters.Length; i++)
            Compare(candidateParameters[i].Type, currentParameters[i].Type);

        return candidateBetter == currentBetter ? 0 : candidateBetter ? 1 : -1;

        void Compare(TypeSymbol left, TypeSymbol right)
        {
            if (left is NullableTypeSymbol { UnderlyingType.IsValueType: false } leftNullable)
                left = leftNullable.UnderlyingType;
            if (right is NullableTypeSymbol { UnderlyingType.IsValueType: false } rightNullable)
                right = rightNullable.UnderlyingType;
            if (left is TypeParameterSymbol || right is TypeParameterSymbol)
            {
                candidateBetter |= left is not TypeParameterSymbol;
                currentBetter |= right is not TypeParameterSymbol;
            }
            else if (left is ArrayTypeSymbol leftArray && right is ArrayTypeSymbol rightArray &&
                     leftArray.Rank == rightArray.Rank)
            {
                Compare(leftArray.ElementType, rightArray.ElementType);
            }
            else if (left is IStructuralFunctionIdentity leftFunction &&
                     right is IStructuralFunctionIdentity rightFunction &&
                     leftFunction.ParameterTypes.Length == rightFunction.ParameterTypes.Length &&
                     leftFunction.ParameterRefKinds.SequenceEqual(rightFunction.ParameterRefKinds))
            {
                // Native function types have no nominal generic definition. Compare
                // their declared signatures just as we compare delegate type arguments.
                for (var i = 0; i < leftFunction.ParameterTypes.Length; i++)
                    Compare(leftFunction.ParameterTypes[i], rightFunction.ParameterTypes[i]);
                Compare(leftFunction.ReturnType, rightFunction.ReturnType);
            }
            else if (left is NamedTypeSymbol leftNamed && right is NamedTypeSymbol rightNamed &&
                     leftNamed.OriginalDefinition.MetadataIdentityEquals(rightNamed.OriginalDefinition))
            {
                for (var i = 0; i < leftNamed.TypeArguments.Length; i++)
                    Compare(leftNamed.TypeArguments[i], rightNamed.TypeArguments[i]);
            }
        }
    }

    internal static int GetTaskDepth(TypeSymbol? type)
    {
        if (type is null)
            return int.MaxValue;

        var depth = 0;
        var current = type;

        while (current is NamedTypeSymbol named &&
            (named.SpecialType == SpecialType.System_Threading_Tasks_Task ||
             named.OriginalDefinition!.SpecialType == SpecialType.System_Threading_Tasks_Task_T))
        {
            depth++;

            if (named.SpecialType == SpecialType.System_Threading_Tasks_Task)
                break;

            current = named.TypeArguments.Length == 1 ? named.TypeArguments[0] : null;
        }

        return depth;
    }
}
