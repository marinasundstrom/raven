using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal partial class TypeMemberBinder : Binder
{
    public Dictionary<SyntaxNode, Binder> BindPropertyDeclaration(PropertyDeclarationSyntax propertyDecl)
    {
        // NOTE: For extension properties, the container type parameters (e.g. <T, E>) are lowered onto the
        // accessor methods as *method-owned* type parameters. We must bind the declared property type (e.g. Optional<T>)
        // against that lowered identity, otherwise the property type will leak Optional<T> at use sites.
        var propertyTypeSyntax = propertyDecl.Type.Type;
        var hasExplicitTypeAnnotation = PropertyDeclarationFacts.HasExplicitType(propertyDecl);
        var hasBody = HasPropertyBody(propertyDecl);
        var canInferTypeFromInitializer =
            !hasExplicitTypeAnnotation &&
            propertyDecl.Initializer is not null &&
            !hasBody;

        BoundExpression? initializer = null;

        if (canInferTypeFromInitializer)
        {
            var inferenceBinder = CreateMemberInitializerBinder(propertyDecl.Initializer!.Value, propertyDecl.Modifiers.Any(static modifier => modifier.IsKind(SyntaxKind.StaticKeyword)));
            initializer = inferenceBinder.BindExpression(propertyDecl.Initializer!.Value);

            foreach (var diag in inferenceBinder.Diagnostics.AsEnumerable())
                _diagnostics.Report(diag);
        }

        // The real declared type (used for accessor signatures / binding)
        TypeSymbol declaredPropertyType;
        if (hasExplicitTypeAnnotation)
        {
            declaredPropertyType = ResolveTypeSyntaxForSignature(this, propertyTypeSyntax, RefKind.None);
            declaredPropertyType = EnsureTypeValidForStorageLocation(declaredPropertyType, propertyTypeSyntax.GetLocation());
        }
        else if (canInferTypeFromInitializer && initializer?.Type is { } inferredType)
        {
            declaredPropertyType = TypeSymbolNormalization.NormalizeForInference(inferredType);
        }
        else
        {
            declaredPropertyType = Compilation.ErrorTypeSymbol;
            _diagnostics.ReportPropertyTypeAnnotationRequired(
                propertyDecl.Identifier.ValueText,
                propertyDecl.Identifier.GetLocation());
        }

        // The property symbol itself is a marker for extension containers.
        // It must be codegen-safe because the extension container type is not emitted as generic.
        var propertyType = declaredPropertyType;

        var modifiers = propertyDecl.Modifiers;
        ReportOpenMemberModifier(modifiers, "property", propertyDecl.Identifier.ValueText);
        ReportRedundantPublicModifierIfNeeded(modifiers);
        var hasStaticModifier = modifiers.Any(m => m.Kind == SyntaxKind.StaticKeyword);
        var isStatic = hasStaticModifier;
        if (_containingType is SourceNamedTypeSymbol { IsReadOnly: true } and not SourceUnionSymbol &&
            !isStatic &&
            propertyDecl.BindingKeyword.IsKind(SyntaxKind.VarKeyword))
        {
            _diagnostics.ReportReadonlyStructMemberMustBeReadonly(
                propertyDecl.Identifier.ValueText,
                propertyDecl.Identifier.GetLocation());
        }
        var isAbstract = modifiers.Any(m => m.Kind == SyntaxKind.AbstractKeyword)
            || _containingType.TypeKind == TypeKind.Interface && propertyDecl.ExpressionBody is null
                && propertyDecl.AccessorList is { } interfaceAccessors
                && interfaceAccessors.Accessors.All(a => a.Body is null && a.ExpressionBody is null);
        var isVirtual = modifiers.Any(m => m.Kind == SyntaxKind.VirtualKeyword);
        var isOverride = modifiers.Any(m => m.Kind == SyntaxKind.OverrideKeyword);
        var isSealed = modifiers.Any(m => m.Kind is SyntaxKind.SealedKeyword or SyntaxKind.FinalKeyword);
        var hasNewModifier = modifiers.Any(m => m.Kind == SyntaxKind.NewKeyword);
        var isRequired = modifiers.Any(m => m.Kind == SyntaxKind.RequiredKeyword);
        var isPartial = modifiers.Any(m => m.Kind == SyntaxKind.PartialKeyword);
        var defaultAccessibility = GetDefaultMemberAccessibility();
        var propertyAccessibility = AccessibilityUtilities.DetermineAccessibility(modifiers, defaultAccessibility);
        var explicitInterfaceSpecifier = propertyDecl.ExplicitInterfaceSpecifier;
        var identifierToken = ResolveExplicitInterfaceIdentifier(propertyDecl.Identifier, explicitInterfaceSpecifier);
        var propertyName = identifierToken.ValueText;
        var location = identifierToken.GetLocation();
        ReportMemberNameMatchesContainingTypeIfNeeded(propertyName, location);
        var metadataName = propertyName;
        NamedTypeSymbol? explicitInterfaceType = null;
        string? explicitInterfaceMetadataName = null;
        PropertySymbol? explicitInterfaceProperty = null;

        var isExtensionContainer = IsExtensionContainer;
        var isExtensionMember = isExtensionContainer && !hasStaticModifier;
        var isPartialDefinitionSyntax = isPartial && !hasBody && propertyDecl.Initializer is null &&
            propertyDecl.AccessorList is { Accessors.Count: > 0 };
        var isPartialImplementationSyntax = isPartial && hasBody;

        if (isPartial && _containingType is not SourceNamedTypeSymbol { HasPartialModifier: true })
        {
            _diagnostics.ReportPartialPropertyRequiresPartialType(
                propertyName,
                location);
        }

        if (isExtensionMember)
        {
            // Marker-only: real generic type parameters belong on accessor methods.
            propertyType = Compilation.GetSpecialType(SpecialType.System_Object);
        }

        if (isExtensionContainer)
        {
            isAbstract = false;
            isVirtual = false;
            isOverride = false;
            isSealed = false;
            propertyAccessibility = modifiers.Any(m => m.Kind == SyntaxKind.InternalKeyword)
                ? Accessibility.Internal
                : Accessibility.Public;

            if (isExtensionMember)
                isStatic = false;
        }

        if (isPartial)
        {
            if (isExtensionContainer)
                _diagnostics.ReportModifierNotValidOnMember("partial", "extension property", propertyName, location);

            if (_containingType.TypeKind == TypeKind.Interface)
                _diagnostics.ReportModifierNotValidOnMember("partial", "interface property", propertyName, location);

            if (explicitInterfaceSpecifier is not null)
                _diagnostics.ReportModifierNotValidOnMember("partial", "explicit interface property", propertyName, location);

            if (isAbstract)
                _diagnostics.ReportModifierNotValidOnMember("partial", "abstract property", propertyName, location);

            if (!isPartialDefinitionSyntax && !isPartialImplementationSyntax)
            {
                _diagnostics.ReportPartialPropertyImplementationCannotBeAuto(
                    propertyName,
                    location);
            }
        }

        if (explicitInterfaceSpecifier is not null)
        {
            var resolved = ResolveNamedTypeSyntax(this, explicitInterfaceSpecifier.Name);
            if (resolved is NamedTypeSymbol interfaceType && interfaceType.TypeKind == TypeKind.Interface)
            {
                explicitInterfaceType = interfaceType;
                var interfaceMetadataName = GetInterfaceMetadataName(interfaceType);
                metadataName = $"{interfaceMetadataName}.{propertyName}";
                explicitInterfaceMetadataName = interfaceMetadataName;
                propertyAccessibility = Accessibility.Private;

                if (!ImplementsInterface(interfaceType))
                {
                    _diagnostics.ReportContainingTypeDoesNotImplementInterface(
                        _containingType.Name,
                        interfaceType.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat),
                        explicitInterfaceSpecifier.Name.GetLocation());
                }

                explicitInterfaceProperty = FindExplicitInterfacePropertyImplementation(
                    interfaceType,
                    propertyName,
                    propertyType,
                    isIndexer: false,
                    parameters: Array.Empty<(TypeSymbol type, RefKind refKind)>());

                if (explicitInterfaceProperty is null)
                {
                    _diagnostics.ReportExplicitInterfaceMemberNotFound(
                        interfaceType.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat),
                        propertyName,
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
            propertyName,
            location);

        ValidateInheritanceModifiers(
            ref isAbstract,
            ref isVirtual,
            isOverride,
            ref isSealed,
            isStatic,
            propertyName,
            location);

        ValidateAbstractMemberInNonAbstractType(isAbstract, propertyName, location);

        if (isSealed && !isOverride && _containingType.TypeKind != TypeKind.Interface)
        {
            _diagnostics.ReportSealedMemberMustOverride(propertyName, location);
            isSealed = false;
        }

        if (isStatic && (isVirtual || isOverride))
        {
            if (isVirtual)
                _diagnostics.ReportStaticMemberCannotBeVirtualOrOverride(propertyName, "virtual", location);
            if (isOverride)
                _diagnostics.ReportStaticMemberCannotBeVirtualOrOverride(propertyName, "override", location);

            isVirtual = false;
            isOverride = false;
            isSealed = false;
        }

        if (isVirtual && !isOverride && _containingType.IsClosed && _containingType.TypeKind != TypeKind.Interface)
        {
            _diagnostics.ReportVirtualMemberInClosedType(propertyName, _containingType.Name, location);
            isVirtual = false;
        }

        if (explicitInterfaceType is null)
            ValidateInterfaceMemberAccessibility(propertyAccessibility,
                propertyDecl.ExpressionBody is not null || propertyDecl.AccessorList is { } propertyAccessors &&
                    propertyAccessors.Accessors.All(a => a.Body is not null || a.ExpressionBody is not null),
                isStatic, isAbstract, ref isVirtual, isSealed, propertyName, location);

        TypeSymbol? receiverType = null;

        ValidateTypeAccessibility(
            isExtensionMember ? declaredPropertyType : propertyType,
            propertyAccessibility,
            "property",
            GetMemberDisplayName(propertyName),
            "property",
            propertyTypeSyntax.GetLocation());

        PropertySymbol propertySymbol;
        SourcePropertySymbol? sourcePropertySymbol = null;

        if (isExtensionMember)
        {
            // No marker properties for extension properties; synthesize property symbol from accessors.
            propertySymbol = new SynthesizedExtensionPropertySymbol(
                _containingType,
                [propertyDecl.GetLocation()],
                [propertyDecl.GetReference()],
                name: propertyName,
                declaredType: propertyType);
        }
        else
        {
            sourcePropertySymbol = TryGetExistingEffectivePropertySymbol(
                propertyName, isStatic, propertyDecl, propertyType, metadataName,
                isPartialDefinitionSyntax, isPartialImplementationSyntax);
            if (sourcePropertySymbol is not null)
            {
                SemanticModel.RegisterPropertySymbol(propertyDecl, sourcePropertySymbol);
            }
            else
            {
                sourcePropertySymbol = SemanticModel.GetOrCreatePropertySymbolForBinding(
                    propertyDecl,
                    () => new SourcePropertySymbol(
                        propertyName,
                        propertyType,
                        _containingType,
                        _containingType,
                        CurrentNamespace!.AsSourceNamespace(),
                        [propertyDecl.GetLocation()],
                        [propertyDecl.GetReference()],
                        isStatic: isStatic,
                        metadataName: metadataName,
                        declaredAccessibility: propertyAccessibility));
            }

            propertySymbol = sourcePropertySymbol;
        }

        if (isRequired && sourcePropertySymbol is not null)
            sourcePropertySymbol.MarkAsRequired();

        if (explicitInterfaceProperty is not null && sourcePropertySymbol is not null)
            sourcePropertySymbol.SetExplicitInterfaceImplementations(ImmutableArray.Create(explicitInterfaceProperty));

        if (isPartial && sourcePropertySymbol is not null)
        {
            if (isPartialImplementationSyntax)
                sourcePropertySymbol.MarkAsPartialImplementation();
            else if (isPartialDefinitionSyntax)
                sourcePropertySymbol.MarkAsPartialDefinition();
        }

        // Bind property initializer (if any) with the property's declared type as target type.
        if (propertyDecl.Initializer is not null)
        {
            if (initializer is null)
            {
                var exprBinder = CreateMemberInitializerBinder(propertyDecl.Initializer.Value, isStatic);
                initializer = exprBinder.BindExpressionWithTargetTypeForSemanticQuery(
                    propertyDecl.Initializer.Value,
                    propertyType);

                foreach (var diag in exprBinder.Diagnostics.AsEnumerable())
                    _diagnostics.Report(diag);
            }

            if (initializer is not null)
                initializer = ConvertMemberInitializer(initializer, propertyType, propertyDecl.Initializer.Value);
        }

        bool? declaredMutable = propertyDecl.BindingKeyword.Kind switch
        {
            SyntaxKind.VarKeyword => true,
            SyntaxKind.ValKeyword => false,
            _ => null,
        };

        var hasAutoAccessorList = !isPartial && !hasBody && propertyDecl.AccessorList is { IsMissing: false };
        var shorthand = sourcePropertySymbol is not null && !isExtensionContainer &&
            propertyDecl.ExpressionBody is null && propertyDecl.AccessorList is null or { IsMissing: true };
        var isImplicitInterfaceContractProperty = shorthand && _containingType.TypeKind == TypeKind.Interface;
        var implicitStorage = shorthand && !isImplicitInterfaceContractProperty;
        var fieldOnly = implicitStorage && propertyAccessibility == Accessibility.Private;
        var hasGetter = propertyDecl.ExpressionBody is not null || shorthand && !fieldOnly;
        var hasSetAccessor = false;
        var hasInitAccessor = false;
        if (propertyDecl.AccessorList is { } list)
        {
            foreach (var accessor in list.Accessors)
            {
                hasGetter |= accessor.Kind == SyntaxKind.GetAccessorDeclaration;
                hasSetAccessor |= accessor.Kind == SyntaxKind.SetAccessorDeclaration;
                hasInitAccessor |= accessor.Kind == SyntaxKind.InitAccessorDeclaration;
            }
        }

        var hasSetter = hasSetAccessor || hasInitAccessor || shorthand && declaredMutable == true;
        if (!isAbstract && !isExtensionContainer && _containingType.TypeKind != TypeKind.Interface &&
            sourcePropertySymbol is not null &&
            (hasAutoAccessorList || implicitStorage || PropertyDeclarationFacts.UsesField(propertyDecl)))
        {
            propertyType = BindPropertyStorage(sourcePropertySymbol, propertyDecl, propertyType, initializer,
                fieldOnly, implicitStorage, hasAutoAccessorList, declaredMutable != false, hasSetAccessor);
            hasGetter = true;
        }

        if (propertyDecl.BindingKeyword.Kind == SyntaxKind.None)
        {
            _diagnostics.ReportPropertyDeclarationRequiresBindingKeyword(
                propertyName,
                propertyDecl.Identifier.GetLocation());
        }

        if (declaredMutable == true && !hasSetter && propertyDecl.Initializer is null)
        {
            _diagnostics.ReportVarPropertyRequiresWritableShape(
                propertyName,
                propertyDecl.BindingKeyword.GetLocation());
        }

        PropertySymbol? overridden = null;
        if (isOverride)
        {
            overridden = ResolvePropertyOverride(propertyName, propertyType, isStatic, false, [],
                hasGetter, hasSetter, location);
            isOverride = isVirtual = overridden is not null;
            isSealed &= isOverride;
        }
        else if (explicitInterfaceType is null && !isExtensionContainer && !hasNewModifier)
        {
            var hidden = FindPropertyOverrideCandidate(
                SemanticModel, _containingType.BaseType, propertyName, propertyType, isStatic, isIndexer: false,
                parameters: []);
            if (hidden is not null && AccessibilityUtilities.IsAccessible(hidden, _containingType))
                ReportMemberHidingIfNeeded(hidden, propertyName, hasNewModifier, location);
        }

        var overriddenGetter = overridden?.GetMethod;
        var overriddenSetter = overridden?.SetMethod;
        var duplicateProperty = _containingType.GetMembers(propertyName)
            .OfType<PropertySymbol>()
            .FirstOrDefault(p =>
                !ReferenceEquals(p, propertySymbol) &&
                !IsSameEffectiveDeclaration(p, propertyDecl) &&
                p.MetadataName == metadataName &&
                !p.IsIndexer &&
                p.IsStatic == isStatic &&
                TypesMatchForExplicitImplementation(p.Type, propertyType));

        if (duplicateProperty is not null)
        {
            _diagnostics.ReportTypeAlreadyDefinesMember(_containingType.Name, propertyName, location);
        }

        var binders = new Dictionary<SyntaxNode, Binder>();
        SourceMethodSymbol? getMethod = null;
        SourceMethodSymbol? setMethod = null;
        var prefix = explicitInterfaceMetadataName is null ? string.Empty : explicitInterfaceMetadataName + ".";
        var accessors = propertyDecl.AccessorList?.Accessors ?? default;
        var arrow = propertyDecl.ExpressionBody;
        var count = propertyDecl.AccessorList is null && arrow is not null ? 1 : accessors.Count;
        var getterAccessibility = propertyAccessibility;
        var sourceNamespace = CurrentNamespace!.AsSourceNamespace();
        for (var ordinal = 0; ordinal < count; ordinal++)
        {
            var accessor = propertyDecl.AccessorList is null ? null : accessors[ordinal];
            var kind = accessor?.Kind ?? SyntaxKind.GetAccessorDeclaration;
            var isGet = kind == SyntaxKind.GetAccessorDeclaration;
            var isInit = kind == SyntaxKind.InitAccessorDeclaration;
            if (!isGet && !isInit && kind != SyntaxKind.SetAccessorDeclaration)
                continue;

            var syntax = (SyntaxNode?)accessor ?? propertyDecl;
            var accessibility = explicitInterfaceType is not null || accessor is null ? propertyAccessibility :
                AccessibilityUtilities.DetermineAccessibility(accessor.Modifiers, propertyAccessibility);
            if (isGet && getMethod is null)
                getterAccessibility = accessibility;

            var name = prefix + (isGet ? "get_" : "set_") + propertyName;
            var inherited = isGet ? overriddenGetter : overriddenSetter;
            var accessorVirtual = isVirtual;
            var accessorSealed = isSealed && (inherited is not null || _containingType.TypeKind == TypeKind.Interface);
            var accessorHasBody = accessor is null || accessor.Body is not null || accessor.ExpressionBody is not null;
            if (accessor is not null && _containingType.TypeKind == TypeKind.Interface &&
                explicitInterfaceType is null && accessibility == Accessibility.Private)
            {
                accessorVirtual = false;
                ValidateInterfaceMemberAccessibility(accessibility, accessorHasBody, isStatic, isAbstract,
                    ref accessorVirtual, accessorSealed, name, syntax.GetLocation());
            }

            var isAsync = accessor is not null && accessor.Modifiers.Any(static m => m.Kind == SyntaxKind.AsyncKeyword);
            if (isGet && isAsync && (!IsValidAsyncReturnType(declaredPropertyType) || declaredPropertyType.TypeKind == TypeKind.Error))
            {
                var display = declaredPropertyType.TypeKind == TypeKind.Error ? propertyTypeSyntax.ToString() :
                    declaredPropertyType.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat);
                var suggestion = AsyncReturnTypeUtilities.GetSuggestedAsyncReturnTypeDisplay(Compilation, declaredPropertyType);
                _diagnostics.ReportAsyncReturnTypeMustBeTaskLike(display, suggestion, propertyTypeSyntax.GetLocation());
            }

            if (isAbstract && accessorHasBody)
                _diagnostics.ReportAbstractMemberCannotHaveBody(accessor is null ? propertyName : name, location);

            var methodKind = isGet ? MethodKind.PropertyGet : isInit ? MethodKind.InitOnly : MethodKind.PropertySet;
            var returnType = isGet ? declaredPropertyType : Compilation.GetSpecialType(SpecialType.System_Unit);
            var method = FindPropertyAccessor(propertySymbol, methodKind, syntax, isPartialImplementationSyntax)
                ?? new SourceMethodSymbol(name, returnType, ImmutableArray<SourceParameterSymbol>.Empty,
                    propertySymbol, _containingType, sourceNamespace, [syntax.GetLocation()], [syntax.GetReference()],
                    isStatic: isStatic || isExtensionContainer, methodKind: methodKind, isAsync: isAsync, isVirtual: accessorVirtual,
                    isOverride: inherited is not null, isSealed: accessorSealed, isAbstract: isAbstract, declaredAccessibility: accessibility);
            method.SetIsStatic(isStatic || isExtensionContainer);
            method.UpdateModifiers(accessorVirtual, inherited is not null, accessorSealed, isAbstract);
            if (isExtensionMember)
            {
                method.MarkDeclaredInExtension();
                method.SetTypeParameters(CreateExtensionTypeParameters(method));
            }

            var binder = new MethodBinder(method, this);
            var valueType = declaredPropertyType;
            SourceParameterSymbol? receiver = null;
            if (isExtensionMember && _extensionReceiverTypeSyntax is { } receiverSyntax)
            {
                // Each accessor owns its generic parameters, including those in the receiver.
                var options = CreateMemberSignatureTypeResolutionOptions(method.TypeParameters);
                binder.EnsureTypeParameterConstraintTypesResolved(method.TypeParameters);
                valueType = ResolveTypeSyntaxForSignature(binder, propertyTypeSyntax, RefKind.None, options);
                var resolved = ResolveExtensionReceiverTypeForMember(binder, method.TypeParameters, options);
                receiverType ??= resolved;
                receiver = new SourceParameterSymbol("self", resolved, method, _containingType, sourceNamespace,
                    [receiverSyntax.GetLocation()], [receiverSyntax.GetReference()]);
            }

            if (isGet && !ReferenceEquals(method.ReturnType, valueType))
                method.SetReturnType(valueType);
            if (isGet)
            {
                if (receiver is not null)
                    method.SetParameters([receiver]);
            }
            else
            {
                var value = new SourceParameterSymbol("value", valueType, method, _containingType,
                    sourceNamespace, [syntax.GetLocation()], [syntax.GetReference()]);
                method.SetParameters(receiver is null ? [value] : [receiver, value]);
            }
            method.MarkSignatureBindingComplete();

            var slot = isGet ? explicitInterfaceProperty?.GetMethod : explicitInterfaceProperty?.SetMethod;
            if (slot is not null)
                method.SetExplicitInterfaceImplementations(ImmutableArray.Create(slot));
            else if (explicitInterfaceType is not null && explicitInterfaceProperty is not null)
                _diagnostics.ReportExplicitInterfaceMemberNotFound(
                    explicitInterfaceType.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat),
                    propertyName, accessor?.Keyword.GetLocation() ?? location);

            if (inherited is not null)
                method.SetOverriddenMethod(inherited);

            // An arrow getter belongs to the property, but its body binder is keyed by the arrow.
            binders[(SyntaxNode?)accessor ?? arrow!] = new MethodBodyBinder(method, binder);
            if (isGet)
                getMethod = method;
            else
                setMethod = method;
        }

        if (propertyDecl.AccessorList is not null)
        {
            if (getMethod is null && propertyDecl.BindingKeyword.Kind is SyntaxKind.ValKeyword or SyntaxKind.VarKeyword &&
                sourcePropertySymbol?.BackingField is not null && !isAbstract && explicitInterfaceType is null)
            {
                getMethod = BindImplicitPropertyAccessor(sourcePropertySymbol, MethodKind.PropertyGet, propertyType,
                    null, overriddenGetter, isVirtual, isSealed, isAbstract, propertyAccessibility);
            }

            if (hasSetAccessor && declaredMutable is not null)
            {
                foreach (var setter in accessors)
                {
                    if (setter.Kind != SyntaxKind.SetAccessorDeclaration)
                        continue;

                    var accessibility = explicitInterfaceType is not null ? Accessibility.Private :
                        AccessibilityUtilities.DetermineAccessibility(setter.Modifiers, propertyAccessibility);
                    if (!declaredMutable.Value && !IsLessAccessible(accessibility, getterAccessibility))
                        _diagnostics.ReportValPropertyCannotDeclareWritableAccessor(
                            propertyName, setter.Keyword.Text, setter.Keyword.GetLocation());
                    else if (declaredMutable.Value && IsLessAccessible(accessibility, propertyAccessibility))
                        _diagnostics.ReportVarPropertyWritableAccessorMustMatchPropertyAccessibility(
                            propertyName, setter.Keyword.Text, setter.Keyword.GetLocation());
                }
            }
        }
        else if (shorthand && !fieldOnly && sourcePropertySymbol is not null)
        {
            var contract = isImplicitInterfaceContractProperty ? propertyDecl : null;
            getMethod = BindImplicitPropertyAccessor(sourcePropertySymbol, MethodKind.PropertyGet, propertyType,
                contract, overriddenGetter, isVirtual, isSealed, isAbstract, propertyAccessibility);
            if (declaredMutable == true)
            {
                setMethod = BindImplicitPropertyAccessor(sourcePropertySymbol, MethodKind.PropertySet, propertyType,
                    contract, overriddenSetter, isVirtual, isSealed, isAbstract, propertyAccessibility);
            }
        }

        if (isExtensionMember && _extensionReceiverTypeSyntax is not null)
        {
            receiverType ??= GetExtensionReceiverType();
            ValidateTypeAccessibility(receiverType, propertyAccessibility, "property",
                GetMemberDisplayName(propertyName), "receiver", _extensionReceiverTypeSyntax.GetLocation());
        }

        if (sourcePropertySymbol is not null)
        {
            if (isPartial)
            {
                getMethod ??= sourcePropertySymbol.GetMethod as SourceMethodSymbol;
                setMethod ??= sourcePropertySymbol.SetMethod as SourceMethodSymbol;
            }
            sourcePropertySymbol.SetAccessors(getMethod, setMethod);
            sourcePropertySymbol.SetMutability(declaredMutable ?? setMethod is { MethodKind: MethodKind.PropertySet });
        }
        else if (propertySymbol is SynthesizedExtensionPropertySymbol synthesized)
        {
            synthesized.SetAccessors(getMethod, setMethod);
        }

        return binders;
    }

    private static bool IsLessAccessible(Accessibility candidate, Accessibility baseline)
    {
        return GetAccessibilityRank(candidate) < GetAccessibilityRank(baseline);
    }

    private static int GetAccessibilityRank(Accessibility accessibility)
    {
        return accessibility switch
        {
            Accessibility.Private => 0,
            Accessibility.ProtectedAndInternal => 1,
            Accessibility.ProtectedAndProtected => 2,
            Accessibility.Internal => 3,
            Accessibility.ProtectedOrInternal => 4,
            _ => 5,
        };
    }
}
