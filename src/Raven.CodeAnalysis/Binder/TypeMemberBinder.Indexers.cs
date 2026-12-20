using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal partial class TypeMemberBinder
{
    public Dictionary<SyntaxNode, Binder> BindIndexerDeclaration(IndexerDeclarationSyntax indexerDecl)
    {
        var modifiers = indexerDecl.Modifiers;
        ReportPartialModifierNotSupported(modifiers, "indexer", "Item");
        var typeSyntax = indexerDecl.Type.Type;
        var propertyType = ResolveTypeSyntaxForSignature(this, typeSyntax, RefKind.None);
        propertyType = EnsureTypeValidForStorageLocation(propertyType, typeSyntax.GetLocation());
        var isExtensionContainer = IsExtensionContainer;
        if (!isExtensionContainer)
            ReportOpenMemberModifier(modifiers, "indexer", "Item");
        ReportRedundantPublicModifierIfNeeded(modifiers);

        var isStatic = false;
        var isAbstract = false;
        var isVirtual = false;
        var isOverride = false;
        var isSealed = false;
        var hasNewModifier = false;
        var hasInternalModifier = false;
        foreach (var modifier in modifiers)
        {
            switch (modifier.Kind)
            {
                case SyntaxKind.StaticKeyword: isStatic = true; break;
                case SyntaxKind.AbstractKeyword: isAbstract = true; break;
                case SyntaxKind.VirtualKeyword: isVirtual = true; break;
                case SyntaxKind.OverrideKeyword: isOverride = true; break;
                case SyntaxKind.SealedKeyword or SyntaxKind.FinalKeyword: isSealed = true; break;
                case SyntaxKind.NewKeyword: hasNewModifier = true; break;
                case SyntaxKind.InternalKeyword: hasInternalModifier = true; break;
            }
        }

        var accessors = indexerDecl.AccessorList?.Accessors ?? default;
        var arrow = indexerDecl.ExpressionBody;
        var hasGetter = arrow is not null;
        var hasSetter = false;
        var anyBody = hasGetter;
        var allBodies = indexerDecl.AccessorList is not null;
        foreach (var accessor in accessors)
        {
            hasGetter |= accessor.Kind == SyntaxKind.GetAccessorDeclaration;
            hasSetter |= accessor.Kind is SyntaxKind.SetAccessorDeclaration or SyntaxKind.InitAccessorDeclaration;
            var hasBody = accessor.Body is not null || accessor.ExpressionBody is not null;
            anyBody |= hasBody;
            allBodies &= hasBody;
        }

        isAbstract |= _containingType.TypeKind == TypeKind.Interface && !anyBody && indexerDecl.AccessorList is not null;
        var indexerAccessibility = AccessibilityUtilities.DetermineAccessibility(modifiers, GetDefaultMemberAccessibility());
        var explicitInterfaceSpecifier = indexerDecl.ExplicitInterfaceSpecifier;
        var location = ResolveExplicitInterfaceIdentifier(indexerDecl.Identifier, explicitInterfaceSpecifier).GetLocation();
        var isExtensionMember = isExtensionContainer && !isStatic;
        var receiverType = isExtensionMember ? GetExtensionReceiverType() : null;
        if (isExtensionContainer)
        {
            foreach (var modifier in modifiers)
            {
                if (modifier.Kind is not (SyntaxKind.PublicKeyword or SyntaxKind.InternalKeyword))
                    _diagnostics.ReportModifierNotValidOnMember(modifier.Text, "extension indexer", "Item", modifier.GetLocation());
            }

            isAbstract = false;
            isVirtual = false;
            isOverride = false;
            isSealed = false;
            indexerAccessibility = hasInternalModifier ? Accessibility.Internal : Accessibility.Public;
        }

        var syntaxParameters = indexerDecl.ParameterList.Parameters;
        var signature = new (TypeSymbol type, RefKind refKind)[syntaxParameters.Count];
        var details = new (bool variadic, ParameterDefaults.Evaluation value, ScopedKind scopedKind)[syntaxParameters.Count];
        var seenOptional = false;
        for (var i = 0; i < syntaxParameters.Count; i++)
        {
            var parameter = syntaxParameters[i];
            var identifier = parameter.Identifier;
            var annotation = parameter.TypeAnnotation?.Type;
            if (annotation is null)
                _diagnostics.ReportParameterTypeAnnotationRequired(identifier.ValueText, identifier.GetLocation());

            ReportParameterModifierByRefTypeConflictIfNeeded(parameter);
            var refKind = ParameterSyntaxUtilities.GetRefKind(parameter);
            var declared = annotation is null ? Compilation.ErrorTypeSymbol :
                ResolveParameterTypeSyntaxForSignature(this, annotation, refKind);
            var type = VariadicParameters.Normalize(Compilation, parameter, declared, identifier.ValueText, _diagnostics, out var variadic);
            var value = ParameterDefaults.Process(parameter, type, identifier.ValueText, _diagnostics, ref seenOptional, context: this);
            var keyword = parameter.BindingKeyword;
            if (keyword.Kind is SyntaxKind.LetKeyword or SyntaxKind.ValKeyword or SyntaxKind.VarKeyword)
                _diagnostics.ReportParameterBindingKeywordNotAllowed(keyword.Text, identifier.ValueText, keyword.GetLocation());

            signature[i] = (type, refKind);
            details[i] = (variadic, value, ParameterSyntaxUtilities.GetScopedKind(parameter, type, _diagnostics));
        }

        var metadataName = "Item";
        NamedTypeSymbol? explicitInterfaceType = null;
        string? explicitInterfaceMetadataName = null;
        PropertySymbol? explicitInterfaceProperty = null;

        if (explicitInterfaceSpecifier is not null)
        {
            var resolved = ResolveNamedTypeSyntax(this, explicitInterfaceSpecifier.Name);
            if (resolved is NamedTypeSymbol interfaceType && interfaceType.TypeKind == TypeKind.Interface)
            {
                explicitInterfaceType = interfaceType;
                var interfaceMetadataName = GetInterfaceMetadataName(interfaceType);
                metadataName = $"{interfaceMetadataName}.Item";
                explicitInterfaceMetadataName = interfaceMetadataName;
                indexerAccessibility = Accessibility.Private;

                if (!ImplementsInterface(interfaceType))
                {
                    _diagnostics.ReportContainingTypeDoesNotImplementInterface(
                        _containingType.Name,
                        interfaceType.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat),
                        explicitInterfaceSpecifier.Name.GetLocation());
                }

                explicitInterfaceProperty = FindExplicitInterfacePropertyImplementation(
                    interfaceType,
                    "Item",
                    propertyType,
                    isIndexer: true,
                    parameters: signature);

                if (explicitInterfaceProperty is null)
                {
                    _diagnostics.ReportExplicitInterfaceMemberNotFound(
                        interfaceType.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat),
                        "Item",
                        location);
                }
            }
            else
            {
                _diagnostics.ReportExplicitInterfaceSpecifierMustBeInterface(explicitInterfaceSpecifier.Name.GetLocation());
            }
        }

        if (explicitInterfaceType is not null)
        {
            isStatic = false;
            isVirtual = false;
            isOverride = false;
            isSealed = false;
            isAbstract = false;
        }

        ReportInstanceMemberInStaticTypeIfNeeded(
            isStatic,
            "Item",
            location);

        ValidateInheritanceModifiers(
            ref isAbstract,
            ref isVirtual,
            isOverride,
            ref isSealed,
            isStatic,
            "Item",
            location);

        ValidateAbstractMemberInNonAbstractType(isAbstract, "Item", location);

        if (isSealed && !isOverride && _containingType.TypeKind != TypeKind.Interface)
        {
            _diagnostics.ReportSealedMemberMustOverride("Item", location);
            isSealed = false;
        }

        if (isStatic && (isVirtual || isOverride))
        {
            if (isVirtual)
                _diagnostics.ReportStaticMemberCannotBeVirtualOrOverride("Item", "virtual", location);
            if (isOverride)
                _diagnostics.ReportStaticMemberCannotBeVirtualOrOverride("Item", "override", location);

            isVirtual = false;
            isOverride = false;
            isSealed = false;
        }

        if (isVirtual && !isOverride && _containingType.IsClosed && _containingType.TypeKind != TypeKind.Interface)
        {
            _diagnostics.ReportVirtualMemberInClosedType("Item", _containingType.Name, location);
            isVirtual = false;
        }

        if (explicitInterfaceType is null)
            ValidateInterfaceMemberAccessibility(indexerAccessibility, arrow is not null || allBodies,
                isStatic, isAbstract, ref isVirtual, isSealed, "Item", location);

        var memberName = GetMemberDisplayName("Item");
        ValidateTypeAccessibility(propertyType, indexerAccessibility, "indexer", memberName, "indexer", typeSyntax.GetLocation());
        if (receiverType is not null && _extensionReceiverTypeSyntax is not null)
            ValidateTypeAccessibility(receiverType, indexerAccessibility, "indexer", memberName,
                "receiver", _extensionReceiverTypeSyntax.GetLocation());

        for (var i = 0; i < syntaxParameters.Count; i++)
        {
            var parameter = syntaxParameters[i];
            ValidateTypeAccessibility(signature[i].type, indexerAccessibility, "indexer", memberName,
                $"parameter '{parameter.Identifier.ValueText}'", parameter.TypeAnnotation?.Type.GetLocation() ?? parameter.Identifier.GetLocation());
        }

        var sourceNamespace = CurrentNamespace!.AsSourceNamespace();
        PropertySymbol propertySymbol = isExtensionMember
            ? new SynthesizedExtensionPropertySymbol(_containingType, [indexerDecl.GetLocation()], [indexerDecl.GetReference()],
                name: "Item", declaredType: propertyType)
            : new SourcePropertySymbol("Item", propertyType, _containingType, _containingType, sourceNamespace,
                [indexerDecl.GetLocation()], [indexerDecl.GetReference()], isIndexer: true, isStatic: isStatic,
                metadataName: metadataName, declaredAccessibility: indexerAccessibility);

        if (explicitInterfaceProperty is not null && propertySymbol is SourcePropertySymbol sourceIndexer)
            sourceIndexer.SetExplicitInterfaceImplementations(ImmutableArray.Create(explicitInterfaceProperty));

        if (indexerDecl.BindingKeyword.Kind == SyntaxKind.VarKeyword && !hasSetter)
            _diagnostics.ReportVarPropertyRequiresWritableShape("indexer", indexerDecl.BindingKeyword.GetLocation());

        PropertySymbol? overridden = null;
        if (isOverride)
        {
            var candidate = FindPropertyOverrideCandidate(SemanticModel, _containingType.BaseType, "Item", propertyType,
                isStatic, true, signature, readOnlyOverride: hasGetter && !hasSetter);
            if (candidate is null || hasGetter && candidate.GetMethod is not { IsVirtual: true })
                _diagnostics.ReportOverrideMemberNotFound("Item", "indexer", location);
            else if (hasGetter && candidate.GetMethod is { IsFinal: true })
                _diagnostics.ReportCannotOverrideSealedMember("Item", candidate.Name, location);
            else if (hasSetter && candidate.SetMethod is not { IsVirtual: true })
                _diagnostics.ReportOverrideMemberNotFound("Item", "indexer", location);
            else if (hasSetter && candidate.SetMethod is { IsFinal: true })
                _diagnostics.ReportCannotOverrideSealedMember("Item", candidate.Name, location);
            else
                overridden = candidate;

            isVirtual = overridden is not null;
            isSealed &= isVirtual;
        }
        else if (explicitInterfaceType is null && !isExtensionContainer && !hasNewModifier)
        {
            var hidden = FindPropertyOverrideCandidate(SemanticModel, _containingType.BaseType, "Item", propertyType,
                isStatic, true, signature);
            if (hidden is not null && AccessibilityUtilities.IsAccessible(hidden, _containingType))
                ReportMemberHidingIfNeeded(hidden, "Item", hasNewModifier, location);
        }

        var getterAccessibility = indexerAccessibility;
        if (indexerDecl.BindingKeyword.Kind == SyntaxKind.ValKeyword && hasSetter && explicitInterfaceType is null)
        {
            foreach (var accessor in accessors)
            {
                if (accessor.Kind != SyntaxKind.GetAccessorDeclaration)
                    continue;

                getterAccessibility = AccessibilityUtilities.DetermineAccessibility(accessor.Modifiers, indexerAccessibility);
                break;
            }
        }

        var binders = new Dictionary<SyntaxNode, Binder>();
        SourceMethodSymbol? getMethod = null;
        SourceMethodSymbol? setMethod = null;
        var prefix = explicitInterfaceMetadataName is null ? string.Empty : explicitInterfaceMetadataName + ".";
        // An arrow getter shares its signature and contracts with an explicit getter.
        // Its declaring syntax is the indexer, but the body binder is keyed by the arrow.
        var count = indexerDecl.AccessorList is null && arrow is not null ? 1 : accessors.Count;
        for (var ordinal = 0; ordinal < count; ordinal++)
        {
            var accessor = indexerDecl.AccessorList is null ? null : accessors[ordinal];
            var kind = accessor?.Kind ?? SyntaxKind.GetAccessorDeclaration;
            var isGet = kind == SyntaxKind.GetAccessorDeclaration;
            var isInit = kind == SyntaxKind.InitAccessorDeclaration;
            if (!isGet && !isInit && kind != SyntaxKind.SetAccessorDeclaration)
                continue;

            var syntax = (SyntaxNode?)accessor ?? indexerDecl;
            var accessibility = explicitInterfaceType is not null || accessor is null ? indexerAccessibility :
                AccessibilityUtilities.DetermineAccessibility(accessor.Modifiers, indexerAccessibility);
            if (kind == SyntaxKind.SetAccessorDeclaration && indexerDecl.BindingKeyword.Kind == SyntaxKind.ValKeyword &&
                !IsLessAccessible(accessibility, getterAccessibility))
                _diagnostics.ReportValPropertyCannotDeclareWritableAccessor("indexer", accessor!.Keyword.Text, accessor.Keyword.GetLocation());

            var name = prefix + (isGet ? "get_Item" : "set_Item");
            var inherited = isGet ? overridden?.GetMethod : overridden?.SetMethod;
            var accessorVirtual = isVirtual;
            var accessorSealed = isSealed && (inherited is not null || _containingType.TypeKind == TypeKind.Interface);
            var hasBody = accessor is null || accessor.Body is not null || accessor.ExpressionBody is not null;
            if (accessor is not null && _containingType.TypeKind == TypeKind.Interface &&
                explicitInterfaceType is null && accessibility == Accessibility.Private)
            {
                accessorVirtual = false;
                ValidateInterfaceMemberAccessibility(accessibility, hasBody, isStatic, isAbstract,
                    ref accessorVirtual, accessorSealed, name, syntax.GetLocation());
            }

            var isAsync = accessor is not null && accessor.Modifiers.Any(m => m.Kind == SyntaxKind.AsyncKeyword);
            if (isGet && isAsync && (!IsValidAsyncReturnType(propertyType) || propertyType.TypeKind == TypeKind.Error))
            {
                var display = propertyType.TypeKind == TypeKind.Error ? typeSyntax.ToString() :
                    propertyType.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat);
                var suggestion = AsyncReturnTypeUtilities.GetSuggestedAsyncReturnTypeDisplay(Compilation, propertyType);
                _diagnostics.ReportAsyncReturnTypeMustBeTaskLike(display, suggestion, typeSyntax.GetLocation());
            }

            if (isAbstract && hasBody)
                _diagnostics.ReportAbstractMemberCannotHaveBody(accessor is null ? "Item" : name, location);

            var method = new SourceMethodSymbol(name, isGet ? propertyType : Compilation.GetSpecialType(SpecialType.System_Unit),
                ImmutableArray<SourceParameterSymbol>.Empty, propertySymbol, _containingType, sourceNamespace,
                [syntax.GetLocation()], [syntax.GetReference()], isStatic: isStatic || isExtensionContainer,
                methodKind: isGet ? MethodKind.PropertyGet : isInit ? MethodKind.InitOnly : MethodKind.PropertySet,
                isAsync: isAsync, isVirtual: accessorVirtual, isOverride: inherited is not null, isSealed: accessorSealed,
                isAbstract: isAbstract, declaredAccessibility: accessibility);

            var parameters = ImmutableArray.CreateBuilder<SourceParameterSymbol>(
                syntaxParameters.Count + (isExtensionMember ? 1 : 0) + (isGet ? 0 : 1));
            if (isExtensionMember)
            {
                method.MarkDeclaredInExtension();
                method.SetTypeParameters(CreateExtensionTypeParameters(method));
            }

            var binder = new MethodBinder(method, this);
            var valueType = propertyType;
            Binder.TypeResolutionOptions? options = null;
            if (isExtensionMember)
            {
                options = CreateMemberSignatureTypeResolutionOptions(method.TypeParameters);
                binder.EnsureTypeParameterConstraintTypesResolved(method.TypeParameters);
                valueType = ResolveTypeSyntaxForSignature(binder, typeSyntax, RefKind.None, options);
                if (isGet)
                    method.SetReturnType(valueType);

                parameters.Add(new SourceParameterSymbol("self",
                    ResolveExtensionReceiverTypeForMember(binder, method.TypeParameters, options),
                    method, _containingType, sourceNamespace,
                    [_extensionReceiverTypeSyntax!.GetLocation()], [_extensionReceiverTypeSyntax.GetReference()]));
            }

            for (var i = 0; i < syntaxParameters.Count; i++)
            {
                var parameter = syntaxParameters[i];
                var (type, refKind) = signature[i];
                var (variadic, value, scopedKind) = details[i];
                if (isExtensionMember && parameter.TypeAnnotation is { } annotation)
                    type = ResolveTypeSyntaxForSignature(binder, annotation.Type, refKind, options);

                parameters.Add(new SourceParameterSymbol(parameter.Identifier.ValueText, type, method, _containingType,
                    sourceNamespace, [parameter.GetLocation()], [parameter.GetReference()], refKind,
                    value.HasExplicitDefaultValue, value.ExplicitDefaultValue, refKind is RefKind.Ref or RefKind.Out,
                    variadic, scopedKind));
            }

            if (!isGet)
                parameters.Add(new SourceParameterSymbol("value", valueType, method, _containingType, sourceNamespace,
                    [syntax.GetLocation()], [syntax.GetReference()]));

            method.SetParameters(parameters.MoveToImmutable());
            var slot = isGet ? explicitInterfaceProperty?.GetMethod : explicitInterfaceProperty?.SetMethod;
            if ((slot ?? inherited) is { } contract)
                RefSafetyContractAnalyzer.ReportWeakenedParameterContracts(contract, method, syntaxParameters, _diagnostics);

            if (slot is not null)
                method.SetExplicitInterfaceImplementations(ImmutableArray.Create(slot));
            else if (explicitInterfaceType is not null && explicitInterfaceProperty is not null)
                _diagnostics.ReportExplicitInterfaceMemberNotFound(
                    explicitInterfaceType.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat),
                    "Item", accessor?.Keyword.GetLocation() ?? location);

            if (inherited is not null)
                method.SetOverriddenMethod(inherited);

            binders[(SyntaxNode?)accessor ?? arrow!] = new MethodBodyBinder(method, binder);
            if (isGet)
                getMethod = method;
            else
                setMethod = method;
        }

        if (propertySymbol is SynthesizedExtensionPropertySymbol extensionProperty)
            extensionProperty.SetAccessors(getMethod, setMethod);
        else ((SourcePropertySymbol)propertySymbol).SetAccessors(getMethod, setMethod);

        return binders;
    }
}
