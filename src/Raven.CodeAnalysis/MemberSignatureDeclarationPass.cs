using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal static partial class MemberSignatureDeclarationPass
{
    public static void DeclarePropertySignature(SemanticModel semanticModel, PropertyDeclarationSyntax propertyDeclaration)
    {
        var compilation = semanticModel.Compilation;
        var retry = compilation.TryGetPropertySymbol(propertyDeclaration, out var existing);
        if (retry && (existing is not SourcePropertySymbol source || !source.Type.ContainsErrorType()))
            return;

        if (PropertyOwner(compilation, propertyDeclaration) is not { } owner)
            return;

        var syntax = propertyDeclaration.Type.Type;
        var type = ResolveSkeletonType(semanticModel, syntax, compilation.ErrorTypeSymbol, owner);
        if (retry && type.ContainsErrorType())
            return;

        var modifiers = propertyDeclaration.Modifiers;
        var property = new SourcePropertySymbol(propertyDeclaration.Identifier.ValueText, type, owner, owner,
            owner.ContainingNamespace, [propertyDeclaration.GetLocation()], [propertyDeclaration.GetReference()],
            isStatic: Has(modifiers, SyntaxKind.StaticKeyword),
            declaredAccessibility: AccessibilityUtilities.DetermineAccessibility(modifiers, Accessibility.Public));
        if (Has(modifiers, SyntaxKind.RequiredKeyword))
            property.MarkAsRequired();

        var mutable = propertyDeclaration.BindingKeyword.Kind == SyntaxKind.VarKeyword;
        property.SetMutability(mutable);
        var list = propertyDeclaration.AccessorList;
        AccessorDeclarationSyntax? getter = null;
        AccessorDeclarationSyntax? writer = null;
        var noBodies = propertyDeclaration.ExpressionBody is null;
        var allBodies = propertyDeclaration.ExpressionBody is not null;
        if (list is not null)
        {
            allBodies = true;
            foreach (var accessor in list.Accessors)
            {
                var hasBody = accessor.Body is not null || accessor.ExpressionBody is not null;
                noBodies &= !hasBody;
                allBodies &= hasBody;
                if (accessor.Kind == SyntaxKind.GetAccessorDeclaration)
                {
                    getter ??= accessor;
                    CheckAsyncGetter(semanticModel, accessor, type, syntax);
                }
                else if (accessor.Kind is SyntaxKind.SetAccessorDeclaration or SyntaxKind.InitAccessorDeclaration)
                    writer ??= accessor;
            }
        }

        var isAbstract = Has(modifiers, SyntaxKind.AbstractKeyword) || owner.TypeKind == TypeKind.Interface && noBodies;
        var factory = new AccessorFactory(compilation, propertyDeclaration, owner, property, type, isAbstract, allBodies);
        var implicitStorage = (list is null || list.IsMissing) && propertyDeclaration.ExpressionBody is null;
        var needsGetter = getter is not null || implicitStorage || propertyDeclaration.ExpressionBody is not null ||
            !isAbstract && owner.TypeKind != TypeKind.Interface && (noBodies || PropertyDeclarationFacts.UsesField(propertyDeclaration));
        var setterKind = writer?.Kind == SyntaxKind.InitAccessorDeclaration ? MethodKind.InitOnly : MethodKind.PropertySet;
        property.SetAccessors(
            needsGetter ? factory.Create(getter, MethodKind.PropertyGet, "get_") : null,
            writer is not null || implicitStorage && mutable ? factory.Create(writer, setterKind, "set_") : null);
        compilation.RegisterPropertySymbol(propertyDeclaration, property);
    }

    private static SourceNamedTypeSymbol? PropertyOwner(Compilation compilation, BasePropertyDeclarationSyntax declaration)
    {
        // Receiver and interface identities and partial members require the full binder.
        if (declaration.ExplicitInterfaceSpecifier is not null || Has(declaration.Modifiers, SyntaxKind.PartialKeyword) ||
            !PropertyDeclarationFacts.HasExplicitType(declaration))
            return null;

        var owner = GetContainingDeclaredType(compilation, declaration);
        return owner is { IsExtensionDeclaration: false } ? owner : null;
    }

    public static void DeclareIndexerSignature(SemanticModel semanticModel, IndexerDeclarationSyntax indexerDeclaration)
    {
        var compilation = semanticModel.Compilation;
        if (PropertyOwner(compilation, indexerDeclaration) is not { } owner)
            return;

        foreach (var parameter in indexerDeclaration.ParameterList.Parameters)
        {
            if (parameter.TypeAnnotation is null)
                semanticModel.ReportDeclarationParameterTypeAnnotationRequired(parameter.Identifier.ValueText, parameter.Identifier.GetLocation());

            if (parameter.BindingKeyword.Kind is SyntaxKind.LetKeyword or SyntaxKind.ValKeyword or SyntaxKind.VarKeyword)
                semanticModel.ReportDeclarationParameterBindingKeywordNotAllowed(parameter.BindingKeyword.Text,
                    parameter.Identifier.ValueText, parameter.BindingKeyword.GetLocation());
        }

        var syntax = indexerDeclaration.Type.Type;
        var type = ResolveSkeletonType(semanticModel, syntax, compilation.ErrorTypeSymbol, owner);
        if (type.TypeKind == TypeKind.Error && syntax is IdentifierNameSyntax identifier)
            semanticModel.ReportDeclarationNameDoesNotExist(identifier.Identifier.ValueText, syntax.GetLocation());

        if (indexerDeclaration.AccessorList is { } list)
            foreach (var accessor in list.Accessors)
                if (accessor.Kind == SyntaxKind.GetAccessorDeclaration)
                    CheckAsyncGetter(semanticModel, accessor, type, syntax);
    }

    private static void CheckAsyncGetter(SemanticModel model, AccessorDeclarationSyntax getter, TypeSymbol type, TypeSyntax syntax)
    {
        if (!Has(getter.Modifiers, SyntaxKind.AsyncKeyword) || AsyncReturnTypeUtilities.IsValidAsyncReturnType(type, allowErrorType: false))
            return;

        var display = type.TypeKind == TypeKind.Error ? syntax.ToString() : type.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat);
        var suggested = AsyncReturnTypeUtilities.GetSuggestedAsyncReturnTypeDisplay(model.Compilation, type);
        model.ReportDeclarationAsyncReturnTypeMustBeTaskLike(display, suggested, syntax.GetLocation());
    }

    public static void DeclareFieldSignature(SemanticModel semanticModel, FieldDeclarationSyntax fieldDeclaration)
    {
        var compilation = semanticModel.Compilation;
        if (GetContainingDeclaredType(compilation, fieldDeclaration) is not { IsExtensionDeclaration: false } owner)
            return;

        var modifiers = fieldDeclaration.Modifiers;
        var isStatic = Has(modifiers, SyntaxKind.StaticKeyword);
        var mutable = !Has(modifiers, SyntaxKind.ReadonlyKeyword);
        var required = Has(modifiers, SyntaxKind.RequiredKeyword);
        var accessibility = AccessibilityUtilities.DetermineAccessibility(modifiers, Accessibility.Public);
        foreach (var declarator in fieldDeclaration.Declaration.Declarators)
        {
            if (declarator.Initializer is not null || declarator.TypeAnnotation?.Type is not { } syntax ||
                FieldDeclared(owner, declarator))
                continue;

            var type = ResolveSkeletonType(semanticModel, syntax, compilation.ErrorTypeSymbol, owner);
            if (type.TypeKind == TypeKind.Error)
                continue;

            var field = new SourceFieldSymbol(declarator.Identifier.ValueText, type, isStatic, mutable, false, null,
                owner, owner, owner.ContainingNamespace, [declarator.GetLocation()],
                [declarator.GetReference(), fieldDeclaration.GetReference()], declaredAccessibility: accessibility);
            if (required)
                field.MarkAsRequired();
        }
    }

    private static bool FieldDeclared(SourceNamedTypeSymbol owner, VariableDeclaratorSyntax declarator)
    {
        foreach (var member in owner.GetDeclaredMembersWithoutEnsuring(declarator.Identifier.ValueText))
            if (member is FieldSymbol field && SymbolDeclarationUtilities.HasDeclaringSpan(field, declarator))
                return true;

        return false;
    }

    public static void DeclareEventSignature(SemanticModel semanticModel, EventDeclarationSyntax eventDeclaration)
    {
        var compilation = semanticModel.Compilation;
        var modifiers = eventDeclaration.Modifiers;
        if (compilation.TryGetEventSymbol(eventDeclaration, out _) || eventDeclaration.ExplicitInterfaceSpecifier is not null ||
            Has(modifiers, SyntaxKind.PartialKeyword) ||
            GetContainingDeclaredType(compilation, eventDeclaration) is not { IsExtensionDeclaration: false } owner)
            return;

        var type = ResolveSkeletonType(semanticModel, eventDeclaration.Type.Type, compilation.ErrorTypeSymbol, owner);
        if (type.TypeKind == TypeKind.Error)
            return;

        var symbol = new SourceEventSymbol(eventDeclaration.Identifier.ValueText, type, owner, owner, owner.ContainingNamespace,
            [eventDeclaration.GetLocation()], [eventDeclaration.GetReference()], isStatic: Has(modifiers, SyntaxKind.StaticKeyword),
            declaredAccessibility: AccessibilityUtilities.DetermineAccessibility(modifiers, Accessibility.Public));

        AccessorDeclarationSyntax? adder = null;
        AccessorDeclarationSyntax? remover = null;
        var allBodies = false;
        if (eventDeclaration.AccessorList is { } list)
        {
            allBodies = true;
            foreach (var accessor in list.Accessors)
            {
                allBodies &= accessor.Body is not null || accessor.ExpressionBody is not null;
                if (accessor.Kind == SyntaxKind.AddAccessorDeclaration)
                    adder ??= accessor;
                else if (accessor.Kind == SyntaxKind.RemoveAccessorDeclaration)
                    remover ??= accessor;
            }
        }

        var isAbstract = Has(modifiers, SyntaxKind.AbstractKeyword) ||
            owner.TypeKind == TypeKind.Interface && !symbol.IsStatic && !allBodies;
        var factory = new AccessorFactory(compilation, eventDeclaration, owner, symbol, type, isAbstract, allBodies);
        symbol.SetAccessors(factory.Create(adder, MethodKind.EventAdd, "add_"), factory.Create(remover, MethodKind.EventRemove, "remove_"));
        compilation.RegisterEventSymbol(eventDeclaration, symbol);
    }

    private static bool Has(SyntaxTokenList modifiers, SyntaxKind kind)
    {
        foreach (var modifier in modifiers)
            if (modifier.Kind == kind)
                return true;

        return false;
    }

    private readonly struct AccessorFactory(Compilation compilation, MemberDeclarationSyntax declaration,
        SourceNamedTypeSymbol owner, Symbol member, TypeSymbol type, bool isAbstract, bool allBodies)
    {
        internal SourceMethodSymbol Create(AccessorDeclarationSyntax? accessor, MethodKind kind, string prefix)
        {
            var syntax = (SyntaxNode?)accessor ?? declaration;
            var accessibility = accessor is not null && member is PropertySymbol
                ? AccessibilityUtilities.DetermineAccessibility(accessor.Modifiers, member.DeclaredAccessibility)
                : member.DeclaredAccessibility;
            var modifiers = declaration.Modifiers;
            var isSealed = Has(modifiers, SyntaxKind.SealedKeyword) || Has(modifiers, SyntaxKind.FinalKeyword);
            var isVirtual = Has(modifiers, SyntaxKind.VirtualKeyword) ||
                owner.TypeKind == TypeKind.Interface && !member.IsStatic && allBodies && !isSealed && accessibility != Accessibility.Private;
            var getter = kind == MethodKind.PropertyGet;
            var result = getter ? type : compilation.GetSpecialType(SpecialType.System_Unit);
            var method = new SourceMethodSymbol(prefix + member.Name, result, ImmutableArray<SourceParameterSymbol>.Empty,
                member, owner, owner.ContainingNamespace, [syntax.GetLocation()], [syntax.GetReference()],
                isStatic: member.IsStatic, methodKind: kind, isAsync: accessor is not null && Has(accessor.Modifiers, SyntaxKind.AsyncKeyword),
                isVirtual: isVirtual, isOverride: Has(modifiers, SyntaxKind.OverrideKeyword), isSealed: isSealed,
                isAbstract: isAbstract, declaredAccessibility: accessibility);

            if (!getter)
                method.SetParameters([new SourceParameterSymbol("value", type, method, owner, owner.ContainingNamespace,
                    [declaration.GetLocation()], [declaration.GetReference()])]);

            method.MarkSignatureSkeleton();
            return method;
        }
    }
}
