using System.Collections.Generic;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal partial class TypeMemberBinder
{
    private static readonly SymbolDisplayFormat TypeNameDiagnosticFormat =
        SymbolDisplayFormat.MinimallyQualifiedFormat.WithGenericsOptions(
            SymbolDisplayGenericsOptions.IncludeTypeParameters |
            SymbolDisplayGenericsOptions.IncludeVariance);

    internal static void ValidateDelegateSignatureAccessibility(
        NamedTypeSymbol delegateSymbol,
        DelegateDeclarationSyntax declaration,
        MethodSymbol invoke,
        DiagnosticBag diagnostics)
    {
        // Member identity survives declaration discovery; diagnostics belong to
        // the binder completing this declaration and must be checked there too.
        var name = delegateSymbol.ToDisplayStringKeywordAware(TypeNameDiagnosticFormat);
        ValidateTypeAccessibility(invoke.ReturnType, delegateSymbol.DeclaredAccessibility,
            delegateSymbol.ContainingType, "delegate", name, "return", diagnostics,
            declaration.ReturnType?.Type.GetLocation() ?? declaration.Identifier.GetLocation());
        for (var i = 0; i < invoke.Parameters.Length; i++)
        {
            var parameter = invoke.Parameters[i];
            var syntax = declaration.ParameterList.Parameters[i];
            ValidateTypeAccessibility(parameter.Type, delegateSymbol.DeclaredAccessibility,
                delegateSymbol.ContainingType, "delegate", name, $"parameter '{parameter.Name}'", diagnostics,
                syntax.TypeAnnotation?.Type.GetLocation() ?? syntax.GetLocation());
        }
    }

    internal static void ValidateTypeAccessibility(
        TypeSymbol type,
        Accessibility memberAccessibility,
        NamedTypeSymbol? containingType,
        string memberKind,
        string memberName,
        string typeRole,
        DiagnosticBag diagnostics,
        Location location)
    {
        if (type.TypeKind == TypeKind.Error)
            return;

        var effectiveMemberAccessibility = AccessibilityUtilities.GetEffectiveAccessibility(memberAccessibility, containingType);

        foreach (var inaccessibleType in AccessibilityUtilities.GetLessAccessibleConstituentTypes(type, effectiveMemberAccessibility))
        {
            var typeDisplay = inaccessibleType.ToDisplayStringKeywordAware(TypeNameDiagnosticFormat);
            diagnostics.ReportTypeIsLessAccessibleThanMember(typeRole, typeDisplay, memberKind, memberName, location);
        }
    }

    internal static void ValidateTypeParameterConstraintAccessibility(
        IEnumerable<TypeParameterSymbol> typeParameters,
        Accessibility memberAccessibility,
        NamedTypeSymbol? containingType,
        string memberKind,
        string memberName,
        DiagnosticBag diagnostics)
    {
        foreach (var parameter in typeParameters)
        {
            if (parameter is not SourceTypeParameterSymbol typeParameter)
                continue;

            TypeParameterConstraintAnalyzer.ValidateStructuralConstraints(typeParameter, diagnostics);
            var constraints = typeParameter.ConstraintTypes;
            var references = typeParameter.ConstraintTypeReferences;
            for (var i = 0; i < constraints.Length; i++)
            {
                var constraintType = constraints[i];
                var location = i < references.Length &&
                    references[i].GetSyntax() is TypeSyntax constraintSyntax
                        ? constraintSyntax.GetLocation()
                        : typeParameter.Locations.FirstOrDefault() ?? Location.None;

                ValidateTypeAccessibility(
                    constraintType,
                    memberAccessibility,
                    containingType,
                    memberKind,
                    memberName,
                    "constraint",
                    diagnostics,
                    location);
            }
        }
    }

    private void ValidateTypeAccessibility(
        TypeSymbol type,
        Accessibility memberAccessibility,
        string memberKind,
        string memberName,
        string typeRole,
        Location location)
        => ValidateTypeAccessibility(
            type,
            memberAccessibility,
            _containingType,
            memberKind,
            memberName,
            typeRole,
            _diagnostics,
            location);
}
