using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Macros;
using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal static partial class MemberSignatureDeclarationPass
{
    public static void DeclarePropertySignature(
        SemanticModel semanticModel,
        PropertyDeclarationSyntax propertyDeclaration)
    {
        var compilation = semanticModel.Compilation;

        SourcePropertySymbol? existingProperty = null;
        if (compilation.TryGetPropertySymbol(propertyDeclaration, out var existingSymbol))
        {
            if (existingSymbol is not SourcePropertySymbol existingSourceProperty ||
                !existingSourceProperty.Type.ContainsErrorType())
            {
                return;
            }

            existingProperty = existingSourceProperty;
        }

        if (existingProperty is not null &&
            !existingProperty.Type.ContainsErrorType())
        {
            return;
        }

        if (GetContainingDeclaredType(compilation, propertyDeclaration) is not { } containingType)
            return;

        // Extension and explicit-interface properties need accessor/receiver/interface
        // state from the full binder before their symbols are reliable.
        if (containingType is SourceNamedTypeSymbol { IsExtensionDeclaration: true } ||
            propertyDeclaration.ExplicitInterfaceSpecifier is not null ||
            propertyDeclaration.Modifiers.Any(static modifier => modifier.Kind == SyntaxKind.PartialKeyword))
        {
            return;
        }

        if (!HasExplicitPropertyTypeAnnotation(propertyDeclaration))
            return;

        var propertyTypeSyntax = propertyDeclaration.Type.Type;
        var propertyType = ResolveSkeletonType(semanticModel, propertyTypeSyntax, compilation.ErrorTypeSymbol, containingType);
        if (existingProperty is not null &&
            propertyType.ContainsErrorType())
        {
            return;
        }

        var isStatic = propertyDeclaration.Modifiers.Any(static modifier => modifier.Kind == SyntaxKind.StaticKeyword);
        var propertyAccessibility = AccessibilityUtilities.DetermineAccessibility(
            propertyDeclaration.Modifiers,
            Accessibility.Public);
        var propertySymbol = new SourcePropertySymbol(
            propertyDeclaration.Identifier.ValueText,
            propertyType,
            containingType,
            containingType,
            containingType.ContainingNamespace,
            [propertyDeclaration.GetLocation()],
            [propertyDeclaration.GetReference()],
            isStatic: isStatic,
            declaredAccessibility: propertyAccessibility);

        if (propertyDeclaration.Modifiers.Any(static modifier => modifier.Kind == SyntaxKind.RequiredKeyword))
            propertySymbol.MarkAsRequired();

        ReportAsyncAccessorReturnTypeDiagnostics(
            semanticModel,
            propertyDeclaration.AccessorList?.Accessors,
            propertyType,
            propertyTypeSyntax);

        var explicitGetter = propertyDeclaration.AccessorList?.Accessors
            .FirstOrDefault(static accessor => accessor.Kind == SyntaxKind.GetAccessorDeclaration);
        var explicitSetter = propertyDeclaration.AccessorList?.Accessors
            .FirstOrDefault(static accessor => accessor.Kind == SyntaxKind.SetAccessorDeclaration);
        var implicitGetter = propertyDeclaration.AccessorList is null ||
            propertyDeclaration.ExpressionBody is not null;
        var implicitSetter = propertyDeclaration.AccessorList is null &&
            propertyDeclaration.BindingKeyword.Kind == SyntaxKind.VarKeyword;
        SyntaxNode? getterSyntax = explicitGetter is not null
            ? explicitGetter
            : implicitGetter ? propertyDeclaration : null;
        SyntaxNode? setterSyntax = explicitSetter is not null
            ? explicitSetter
            : implicitSetter ? propertyDeclaration : null;

        propertySymbol.SetMutability(propertyDeclaration.BindingKeyword.Kind == SyntaxKind.VarKeyword);
        propertySymbol.SetAccessors(
            CreatePropertyAccessorSymbol(
                propertyDeclaration,
                getterSyntax,
                propertySymbol,
                containingType,
                MethodKind.PropertyGet,
                "get_" + propertySymbol.Name,
                propertyType,
                propertyAccessibility),
            CreatePropertyAccessorSymbol(
                propertyDeclaration,
                setterSyntax,
                propertySymbol,
                containingType,
                MethodKind.PropertySet,
                "set_" + propertySymbol.Name,
                compilation.GetSpecialType(SpecialType.System_Unit),
                propertyAccessibility));
        compilation.RegisterPropertySymbol(propertyDeclaration, propertySymbol);
    }

    public static void DeclareIndexerSignature(
        SemanticModel semanticModel,
        IndexerDeclarationSyntax indexerDeclaration)
    {
        var compilation = semanticModel.Compilation;

        if (GetContainingDeclaredType(compilation, indexerDeclaration) is not { } containingType)
            return;

        // Extension and explicit-interface indexers need receiver/interface state
        // from the full binder before their symbols are reliable.
        if (containingType is SourceNamedTypeSymbol { IsExtensionDeclaration: true } ||
            indexerDeclaration.ExplicitInterfaceSpecifier is not null ||
            indexerDeclaration.Modifiers.Any(static modifier => modifier.Kind == SyntaxKind.PartialKeyword))
        {
            return;
        }

        if (!HasExplicitPropertyTypeAnnotation(indexerDeclaration))
            return;

        foreach (var parameter in indexerDeclaration.ParameterList.Parameters)
        {
            if (parameter.TypeAnnotation is null)
            {
                semanticModel.ReportDeclarationParameterTypeAnnotationRequired(
                    parameter.Identifier.ValueText,
                    parameter.Identifier.GetLocation());
            }

            if (parameter.BindingKeyword.Kind is SyntaxKind.LetKeyword or SyntaxKind.ValKeyword or SyntaxKind.VarKeyword)
            {
                semanticModel.ReportDeclarationParameterBindingKeywordNotAllowed(
                    parameter.BindingKeyword.Text,
                    parameter.Identifier.ValueText,
                    parameter.BindingKeyword.GetLocation());
            }
        }

        var propertyTypeSyntax = indexerDeclaration.Type.Type;
        var propertyType = ResolveSkeletonType(semanticModel, propertyTypeSyntax, compilation.ErrorTypeSymbol, containingType);
        if (propertyType.TypeKind == TypeKind.Error &&
            propertyTypeSyntax is IdentifierNameSyntax identifierName)
        {
            semanticModel.ReportDeclarationNameDoesNotExist(
                identifierName.Identifier.ValueText,
                propertyTypeSyntax.GetLocation());
        }

        ReportAsyncAccessorReturnTypeDiagnostics(
            semanticModel,
            indexerDeclaration.AccessorList?.Accessors,
            propertyType,
            propertyTypeSyntax);
    }

    public static void DeclareFieldSignature(
        SemanticModel semanticModel,
        FieldDeclarationSyntax fieldDeclaration)
    {
        var compilation = semanticModel.Compilation;

        if (GetContainingDeclaredType(compilation, fieldDeclaration) is not { } containingType)
            return;

        if (containingType is SourceNamedTypeSymbol { IsExtensionDeclaration: true })
            return;

        var isStatic = fieldDeclaration.Modifiers.Any(static modifier => modifier.Kind == SyntaxKind.StaticKeyword);
        var isReadonly = fieldDeclaration.Modifiers.Any(static modifier => modifier.Kind == SyntaxKind.ReadonlyKeyword);
        var isRequired = fieldDeclaration.Modifiers.Any(static modifier => modifier.Kind == SyntaxKind.RequiredKeyword);
        var fieldAccessibility = AccessibilityUtilities.DetermineAccessibility(
            fieldDeclaration.Modifiers,
            Accessibility.Public);

        foreach (var declarator in fieldDeclaration.Declaration.Declarators)
        {
            if (declarator.Initializer is not null ||
                declarator.TypeAnnotation?.Type is not { } typeSyntax ||
                containingType.GetDeclaredMembersWithoutEnsuring(declarator.Identifier.ValueText)
                    .OfType<FieldSymbol>()
                    .Any(field => SymbolDeclarationUtilities.HasDeclaringSpan(field, declarator)))
            {
                continue;
            }

            var fieldType = ResolveSkeletonType(semanticModel, typeSyntax, compilation.ErrorTypeSymbol, containingType);
            if (fieldType.TypeKind == TypeKind.Error)
                continue;

            var isMutable = fieldDeclaration.FieldKeyword.Kind switch
            {
                SyntaxKind.FieldKeyword => !isReadonly,
                _ => !isReadonly,
            };

            var fieldSymbol = new SourceFieldSymbol(
                declarator.Identifier.ValueText,
                fieldType,
                isStatic: isStatic,
                isMutable: isMutable,
                isConst: false,
                constantValue: null!,
                containingType,
                containingType,
                containingType.ContainingNamespace,
                [declarator.GetLocation()],
                [declarator.GetReference(), fieldDeclaration.GetReference()],
                initializer: null,
                declaredAccessibility: fieldAccessibility);

            if (isRequired)
                fieldSymbol.MarkAsRequired();
        }
    }

    private static void ReportAsyncAccessorReturnTypeDiagnostics(
        SemanticModel semanticModel,
        SyntaxList<AccessorDeclarationSyntax>? accessors,
        TypeSymbol propertyType,
        TypeSyntax propertyTypeSyntax)
    {
        if (accessors is null)
            return;

        foreach (var accessor in accessors)
        {
            var isAsyncGetter = accessor.Kind == SyntaxKind.GetAccessorDeclaration &&
                accessor.Modifiers.Any(static modifier => modifier.Kind == SyntaxKind.AsyncKeyword);
            if (!isAsyncGetter)
                continue;

            if (AsyncReturnTypeUtilities.IsValidAsyncReturnType(propertyType, allowErrorType: false))
                continue;

            var display = propertyType.TypeKind == TypeKind.Error
                ? propertyTypeSyntax.ToString()
                : propertyType.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat);
            var suggestedReturnType = AsyncReturnTypeUtilities.GetSuggestedAsyncReturnTypeDisplay(
                semanticModel.Compilation,
                propertyType);
            semanticModel.ReportDeclarationAsyncReturnTypeMustBeTaskLike(
                display,
                suggestedReturnType,
                propertyTypeSyntax.GetLocation());
        }
    }

    public static void DeclareEventSignature(
        SemanticModel semanticModel,
        EventDeclarationSyntax eventDeclaration)
    {
        var compilation = semanticModel.Compilation;

        if (compilation.TryGetEventSymbol(eventDeclaration, out _))
            return;

        if (GetContainingDeclaredType(compilation, eventDeclaration) is not { } containingType)
            return;

        if (containingType is SourceNamedTypeSymbol { IsExtensionDeclaration: true } ||
            eventDeclaration.ExplicitInterfaceSpecifier is not null ||
            eventDeclaration.Modifiers.Any(static modifier => modifier.Kind == SyntaxKind.PartialKeyword))
        {
            return;
        }

        var eventType = ResolveSkeletonType(semanticModel, eventDeclaration.Type.Type, compilation.ErrorTypeSymbol, containingType);
        if (eventType.TypeKind == TypeKind.Error)
            return;

        var isStatic = eventDeclaration.Modifiers.Any(static modifier => modifier.Kind == SyntaxKind.StaticKeyword);
        var eventAccessibility = AccessibilityUtilities.DetermineAccessibility(
            eventDeclaration.Modifiers,
            Accessibility.Public);
        var eventSymbol = new SourceEventSymbol(
            eventDeclaration.Identifier.ValueText,
            eventType,
            containingType,
            containingType,
            containingType.ContainingNamespace,
            [eventDeclaration.GetLocation()],
            [eventDeclaration.GetReference()],
            isStatic: isStatic,
            declaredAccessibility: eventAccessibility);

        eventSymbol.SetAccessors(
            CreateEventAccessorSymbol(
                compilation,
                eventDeclaration,
                eventDeclaration.AccessorList?.Accessors.FirstOrDefault(static accessor => accessor.Kind == SyntaxKind.AddAccessorDeclaration),
                eventSymbol,
                containingType,
                MethodKind.EventAdd,
                "add_" + eventSymbol.Name,
                eventType,
                eventAccessibility),
            CreateEventAccessorSymbol(
                compilation,
                eventDeclaration,
                eventDeclaration.AccessorList?.Accessors.FirstOrDefault(static accessor => accessor.Kind == SyntaxKind.RemoveAccessorDeclaration),
                eventSymbol,
                containingType,
                MethodKind.EventRemove,
                "remove_" + eventSymbol.Name,
                eventType,
                eventAccessibility));
        compilation.RegisterEventSymbol(eventDeclaration, eventSymbol);
    }

    private static SourceMethodSymbol? CreatePropertyAccessorSymbol(
        PropertyDeclarationSyntax propertyDeclaration,
        SyntaxNode? accessorDeclaration,
        SourcePropertySymbol propertySymbol,
        NamedTypeSymbol containingType,
        MethodKind methodKind,
        string name,
        TypeSymbol returnType,
        Accessibility accessibility)
    {
        if (accessorDeclaration is null)
            return null;

        var modifiers = propertyDeclaration.Modifiers;
        var isAbstract = modifiers.Any(static modifier => modifier.Kind == SyntaxKind.AbstractKeyword)
            || containingType.TypeKind == TypeKind.Interface && propertyDeclaration.ExpressionBody is null
                && propertyDeclaration.AccessorList is { } interfaceAccessors
                && interfaceAccessors.Accessors.All(static accessor => accessor.Body is null && accessor.ExpressionBody is null);

        var methodSymbol = new SourceMethodSymbol(
            name,
            returnType,
            ImmutableArray<SourceParameterSymbol>.Empty,
            propertySymbol,
            containingType,
            containingType.ContainingNamespace,
            [accessorDeclaration.GetLocation()],
            [accessorDeclaration.GetReference()],
            isStatic: propertySymbol.IsStatic,
            isVirtual: modifiers.Any(static modifier => modifier.Kind == SyntaxKind.VirtualKeyword),
            isOverride: modifiers.Any(static modifier => modifier.Kind == SyntaxKind.OverrideKeyword),
            isSealed: modifiers.Any(static modifier => modifier.Kind is SyntaxKind.SealedKeyword or SyntaxKind.FinalKeyword),
            isAbstract: isAbstract,
            methodKind: methodKind,
            declaredAccessibility: accessibility);

        if (methodKind == MethodKind.PropertySet)
        {
            methodSymbol.SetParameters([
                new SourceParameterSymbol(
                    "value",
                    propertySymbol.Type,
                    methodSymbol,
                    containingType,
                    containingType.ContainingNamespace,
                    [propertyDeclaration.GetLocation()],
                    [propertyDeclaration.GetReference()])
            ]);
        }

        methodSymbol.MarkSignatureSkeleton();
        return methodSymbol;
    }

    private static SourceMethodSymbol CreateEventAccessorSymbol(
        Compilation compilation,
        EventDeclarationSyntax eventDeclaration,
        AccessorDeclarationSyntax? accessorDeclaration,
        SourceEventSymbol eventSymbol,
        NamedTypeSymbol containingType,
        MethodKind methodKind,
        string name,
        TypeSymbol eventType,
        Accessibility accessibility)
    {
        var location = accessorDeclaration?.GetLocation() ?? eventDeclaration.GetLocation();
        var reference = accessorDeclaration?.GetReference() ?? eventDeclaration.GetReference();
        var methodSymbol = new SourceMethodSymbol(
            name,
            compilation.GetSpecialType(SpecialType.System_Unit),
            ImmutableArray<SourceParameterSymbol>.Empty,
            eventSymbol,
            containingType,
            containingType.ContainingNamespace,
            [location],
            [reference],
            isStatic: eventSymbol.IsStatic,
            methodKind: methodKind,
            declaredAccessibility: accessibility);

        methodSymbol.SetParameters([
            new SourceParameterSymbol(
                "value",
                eventType,
                methodSymbol,
                containingType,
                containingType.ContainingNamespace,
                [eventDeclaration.GetLocation()],
                [eventDeclaration.GetReference()])
        ]);

        return methodSymbol;
    }

    private static bool HasExplicitPropertyTypeAnnotation(PropertyDeclarationSyntax propertyDeclaration)
    {
        if (propertyDeclaration.Type.ColonToken.IsMissing)
            return false;

        return propertyDeclaration.Type.Type switch
        {
            IdentifierNameSyntax { Identifier.IsMissing: true } => false,
            _ => true
        };
    }

    private static bool HasExplicitPropertyTypeAnnotation(IndexerDeclarationSyntax indexerDeclaration)
    {
        if (indexerDeclaration.Type.ColonToken.IsMissing)
            return false;

        return indexerDeclaration.Type.Type switch
        {
            IdentifierNameSyntax { Identifier.IsMissing: true } => false,
            _ => true
        };
    }
}
