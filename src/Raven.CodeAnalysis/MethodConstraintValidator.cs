using System.Collections.Generic;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal static class MethodConstraintValidator
{
    internal static bool SatisfiesMethodConstraints(
        MethodSymbol method,
        ImmutableArray<TypeSymbol> typeArguments,
        MethodConstraintServices services,
        out TypeArgumentConstraintFailure? constraintFailure)
    {
        constraintFailure = null;

        var typeParameters = method.TypeParameters;

        if (typeParameters.Length != typeArguments.Length)
            return true;

        var substitutions = new Dictionary<TypeParameterSymbol, TypeSymbol>(SymbolEqualityComparer.Default);
        for (int i = 0; i < typeParameters.Length; i++)
            substitutions[typeParameters[i]] = typeArguments[i];

        for (int i = 0; i < typeParameters.Length; i++)
        {
            var typeParameter = typeParameters[i];
            var typeArgument = typeArguments[i];
            var constraintKind = typeParameter.ConstraintKind;

            if (constraintKind.HasFlag(TypeParameterConstraintKind.FunctionType) && !SemanticFacts.SatisfiesFunctionTypeConstraint(typeArgument))
            {
                constraintFailure = CreateConstraintFailure(method, typeArgument, "func", typeParameter);
                return false;
            }

            if ((constraintKind & TypeParameterConstraintKind.ReferenceType) != 0 &&
                !SemanticFacts.SatisfiesReferenceTypeConstraint(typeArgument))
            {
                constraintFailure = CreateConstraintFailure(method, typeArgument, "class", typeParameter);
                return false;
            }

            if ((constraintKind & TypeParameterConstraintKind.ValueType) != 0 &&
                !SemanticFacts.SatisfiesValueTypeConstraint(typeArgument))
            {
                constraintFailure = CreateConstraintFailure(method, typeArgument, "struct", typeParameter);
                return false;
            }

            if ((constraintKind & TypeParameterConstraintKind.NotNull) != 0 &&
                !SemanticFacts.SatisfiesNotNullConstraint(typeArgument))
            {
                constraintFailure = CreateConstraintFailure(method, typeArgument, "notnull", typeParameter);
                return false;
            }

            if ((constraintKind & TypeParameterConstraintKind.Constructor) != 0 &&
                !SemanticFacts.SatisfiesConstructorConstraint(typeArgument))
            {
                constraintFailure = CreateConstraintFailure(method, typeArgument, "new()", typeParameter);
                return false;
            }

            if ((constraintKind & TypeParameterConstraintKind.TypeConstraint) == 0)
                continue;

            foreach (var constraintType in typeParameter.ConstraintTypes)
            {
                var substitutedConstraint = OverloadInferenceTypes.SubstituteConstraintType(constraintType, substitutions);

                if (substitutedConstraint is TypeParameterSymbol unsubstituted &&
                    !substitutions.ContainsKey(unsubstituted))
                {
                    continue;
                }

                if (substitutedConstraint is ErrorTypeSymbol)
                    continue;

                if (substitutedConstraint is NamedTypeSymbol namedConstraint)
                {
                    if (!services.SatisfiesTypeConstraint(typeArgument, namedConstraint))
                    {
                        constraintFailure = CreateConstraintFailure(
                            method,
                            typeArgument,
                            namedConstraint.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat),
                            typeParameter);
                        if (AssociatedMismatch(typeArgument, namedConstraint) is { } mismatch)
                            constraintFailure = constraintFailure.Value with { GenericName = method.Name, AssociatedMismatch = mismatch };
                        return false;
                    }

                    continue;
                }

                if (!services.SatisfiesTypeConstraint(typeArgument, substitutedConstraint))
                {
                    constraintFailure = CreateConstraintFailure(
                        method,
                        typeArgument,
                        substitutedConstraint.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat),
                        typeParameter);
                    return false;
                }
            }
        }

        return true;
    }

    private static AssociatedArgumentMismatch? AssociatedMismatch(TypeSymbol receiver, NamedTypeSymbol inferred)
    {
        if (inferred.TypeKind != TypeKind.Interface || inferred.TypeArguments.IsEmpty)
            return null;
        var names = AssociatedTypeBinding.DeclarationNames((NamedTypeSymbol)inferred.OriginalDefinition);
        if (names.IsEmpty || names.Length != inferred.TypeArguments.Length)
            return null;
        IEnumerable<NamedTypeSymbol> interfaces = receiver.AllInterfaces;
        if (receiver is NamedTypeSymbol { TypeKind: TypeKind.Interface } named)
            interfaces = interfaces.Prepend(named);
        var views = interfaces.Where(view => SymbolEqualityComparer.Default.Equals(view.OriginalDefinition, inferred.OriginalDefinition))
            .Distinct<NamedTypeSymbol>(SymbolEqualityComparer.Default).Take(2).ToArray();
        if (views is not [var bound])
            return null;
        var format = SymbolDisplayFormat.MinimallyQualifiedFormat;
        for (int i = 0; i < names.Length; i++)
        {
            var expected = bound.TypeArguments[i];
            var supplied = inferred.TypeArguments[i];
            if (!SymbolEqualityComparer.Default.Equals(expected, supplied))
                return new(expected.ToDisplayStringForDiagnostics(format), receiver.ToDisplayStringForDiagnostics(format),
                    names[i], supplied.ToDisplayStringForDiagnostics(format));
        }
        return null;
    }

    private static TypeArgumentConstraintFailure CreateConstraintFailure(
        MethodSymbol method,
        TypeSymbol typeArgument,
        string constraintDisplay,
        TypeParameterSymbol typeParameter)
    {
        var argumentDisplay = typeArgument.ToDisplayStringForDiagnostics(SymbolDisplayFormat.MinimallyQualifiedFormat);
        var genericDisplayName = method.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat);
        return new TypeArgumentConstraintFailure(argumentDisplay, constraintDisplay, typeParameter.Name, genericDisplayName);
    }
}
