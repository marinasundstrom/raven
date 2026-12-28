using System;
using System.Collections.Generic;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

internal static class GenericArgumentValidation
{
    // Explicit arguments report every failed bound. Overload filtering stops at the first failure.
    internal static bool Validate(MethodConstraintServices services, DiagnosticBag? diagnostics, Symbol definition,
        ImmutableArray<TypeParameterSymbol> parameters, ImmutableArray<TypeSymbol> arguments, Func<int, Location> getArgumentLocation)
    {
        if (parameters.Length != arguments.Length)
            return true;

        var valid = true;
        string? displayName = null;
        Dictionary<TypeParameterSymbol, TypeSymbol>? substitutions = null;
        for (var i = 0; i < parameters.Length; i++)
        {
            var parameter = parameters[i];
            var argument = arguments[i];
            var kind = parameter.ConstraintKind;
            if (!kind.HasFlag(TypeParameterConstraintKind.AllowByRefLike) && SemanticFacts.MayBeRefLike(argument))
                Report(i, "non-ref-like");
            if (kind.HasFlag(TypeParameterConstraintKind.FunctionType) && !SemanticFacts.SatisfiesFunctionTypeConstraint(argument))
                Report(i, "func");
            if (kind.HasFlag(TypeParameterConstraintKind.ReferenceType) && !SemanticFacts.SatisfiesReferenceTypeConstraint(argument))
                Report(i, "class");
            if (kind.HasFlag(TypeParameterConstraintKind.ValueType) && !SemanticFacts.SatisfiesValueTypeConstraint(argument))
                Report(i, "struct");
            if (kind.HasFlag(TypeParameterConstraintKind.NotNull) && !SemanticFacts.SatisfiesNotNullConstraint(argument))
                Report(i, "notnull");
            if (kind.HasFlag(TypeParameterConstraintKind.Constructor) && !SemanticFacts.SatisfiesConstructorConstraint(argument))
                Report(i, "new()");

            if (!kind.HasFlag(TypeParameterConstraintKind.TypeConstraint))
                continue;

            if (substitutions is null)
            {
                substitutions = new(SymbolEqualityComparer.Default);
                for (var j = 0; j < parameters.Length; j++)
                    substitutions[parameters[j]] = arguments[j];
            }

            var constraints = definition is NamedTypeSymbol && parameter.ContainingSymbol is SubstitutedMethodSymbol method &&
                method.TryGetSubstitutedConstraintTypes(parameter, out var substituted) ? substituted : parameter.ConstraintTypes;
            foreach (var bound in constraints)
            {
                var constraint = OverloadInferenceTypes.SubstituteConstraintType(bound, substitutions);
                // A type can still depend on a parameter from an enclosing declaration.
                if (definition is NamedTypeSymbol && constraint is TypeParameterSymbol external && !substitutions.ContainsKey(external))
                    continue;

                if (constraint is ErrorTypeSymbol || services.SatisfiesTypeConstraint(argument, constraint))
                    continue;

                Report(i, constraint.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat));
            }
        }

        return valid;

        void Report(int index, string constraint)
        {
            valid = false;
            if (diagnostics is null)
                return;
            displayName ??= definition.ToDisplayString(SymbolDisplayFormat.MinimallyQualifiedFormat);
            var argument = arguments[index].ToDisplayStringForDiagnostics(SymbolDisplayFormat.MinimallyQualifiedFormat);
            diagnostics.ReportTypeArgumentDoesNotSatisfyConstraint(argument, constraint, parameters[index].Name, displayName,
                getArgumentLocation(index));
        }
    }
}
