using System;
using System.Collections.Generic;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal partial class TypeMemberBinder
{
    private ImmutableArray<TypeParameterSymbol> CreateExtensionTypeParameters(SourceMethodSymbol methodSymbol)
        => IsExtensionContainer && !_containingType.TypeParameters.IsDefaultOrEmpty
            ? TypeParameterInitializer.CreateReceiverParameters(methodSymbol, _containingType)
            : ImmutableArray<TypeParameterSymbol>.Empty;

    private static TypeSymbol ResolveTypeSyntaxForSignature(
        Binder binder,
        TypeSyntax typeSyntax,
        RefKind refKindHint,
        Binder.TypeResolutionOptions? options = null)
    {
        return binder.BindTypeSyntaxAndReport(typeSyntax, options, refKindHint);
    }

    private static TypeSymbol ResolveParameterTypeSyntaxForSignature(
        Binder binder,
        TypeSyntax typeSyntax,
        RefKind refKind,
        Binder.TypeResolutionOptions? options = null)
    {
        var boundTypeSyntax = refKind.IsByRef && typeSyntax is ByRefTypeSyntax byRefType
            ? byRefType.ElementType
            : typeSyntax;

        var resolvedType = ResolveTypeSyntaxForSignature(binder, boundTypeSyntax, RefKind.None, options);
        return binder.EnsureTypeValidForStorageLocation(resolvedType, boundTypeSyntax.GetLocation());
    }

    private Binder.TypeResolutionOptions? CreateMemberSignatureTypeResolutionOptions(
        ImmutableArray<TypeParameterSymbol> memberTypeParameters)
    {
        var container = _containingType.TypeParameters;
        if (container.IsDefaultOrEmpty && memberTypeParameters.IsDefaultOrEmpty)
            return null;

        var map = new Dictionary<string, TypeSymbol>(StringComparer.Ordinal);
        if (!memberTypeParameters.IsDefaultOrEmpty)
            foreach (var parameter in memberTypeParameters)
                map[parameter.Name] = parameter;

        if (!container.IsDefaultOrEmpty)
        {
            // The initializer projects receiver parameters onto the method prefix.
            // These method-owned symbols win even if a later parameter hides one.
            if (IsExtensionContainer && !memberTypeParameters.IsDefaultOrEmpty && memberTypeParameters.Length >= container.Length)
            {
                for (var i = 0; i < container.Length; i++)
                    map[container[i].Name] = memberTypeParameters[i];
            }
            else
            {
                foreach (var parameter in container)
                    map.TryAdd(parameter.Name, parameter);
            }
        }

        return new Binder.TypeResolutionOptions { TypeParameterSubstitutions = map };
    }

    private void ReportParameterModifierByRefTypeConflictIfNeeded(ParameterSyntax parameterSyntax)
    {
        if (parameterSyntax.TypeAnnotation?.Type is not ByRefTypeSyntax)
            return;

        if (parameterSyntax.RefKindKeyword.Kind is not (SyntaxKind.RefKeyword or SyntaxKind.OutKeyword or SyntaxKind.InKeyword))
            return;

        _diagnostics.ReportParameterModifierCannotBeCombinedWithByRefType(
            parameterSyntax.Identifier.ValueText,
            parameterSyntax.RefKindKeyword.Text,
            parameterSyntax.TypeAnnotation.Type.GetLocation());
    }

    private void InitializeMethodTypeParameters(
        SourceMethodSymbol methodSymbol,
        TypeParameterListSyntax? typeParameterList,
        SyntaxList<TypeParameterConstraintClauseSyntax> constraintClauses,
        SyntaxTree? syntaxTree)
    {
        TypeParameterInitializer.ReportUnknownConstraintClauseTypeParameters(
            typeParameterList,
            constraintClauses,
            _diagnostics);

        var hasDeclared = typeParameterList is { Parameters.Count: > 0 };
        var hasExtension = IsExtensionContainer && !_containingType.TypeParameters.IsDefaultOrEmpty;

        if (!hasDeclared && !hasExtension)
            return;

        var declaredCount = typeParameterList?.Parameters.Count ?? 0;
        if (AreMethodTypeParametersInitialized(methodSymbol.TypeParameters, declaredCount, hasExtension))
            return;

        TypeParameterInitializer.InitializeMethodTypeParameters(methodSymbol, _containingType,
            typeParameterList, constraintClauses, syntaxTree,
            receiverParameters: hasExtension ? _containingType.TypeParameters : default);
    }

    private bool AreMethodTypeParametersInitialized(
        ImmutableArray<TypeParameterSymbol> methodTypeParameters,
        int declaredCount,
        bool hasExtension)
    {
        if (methodTypeParameters.IsDefaultOrEmpty)
            return false;

        if (!hasExtension)
            return methodTypeParameters.Length == declaredCount;

        var container = _containingType.TypeParameters;
        if (methodTypeParameters.Length != container.Length + declaredCount)
            return false;

        for (var i = 0; i < container.Length; i++)
        {
            if (!string.Equals(methodTypeParameters[i].Name, container[i].Name, StringComparison.Ordinal))
                return false;
        }

        return true;
    }
}
