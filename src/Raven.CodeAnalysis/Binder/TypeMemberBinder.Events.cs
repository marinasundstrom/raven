using System;
using System.Collections.Generic;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal partial class TypeMemberBinder
{
    public Dictionary<AccessorDeclarationSyntax, Binder> BindEventDeclaration(EventDeclarationSyntax eventDecl)
    {
        var eventType = ResolveTypeSyntaxForSignature(this, eventDecl.Type.Type, RefKind.None);
        var modifiers = eventDecl.Modifiers;
        ReportOpenMemberModifier(modifiers, "event", eventDecl.Identifier.ValueText);
        ReportRedundantPublicModifierIfNeeded(modifiers);
        var isStatic = false;
        var isAbstract = false;
        var isVirtual = false;
        var isOverride = false;
        var isSealed = false;
        var isPartial = false;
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
                case SyntaxKind.PartialKeyword: isPartial = true; break;
                case SyntaxKind.NewKeyword: hasNewModifier = true; break;
                case SyntaxKind.InternalKeyword: hasInternalModifier = true; break;
            }
        }

        var defaultAccessibility = GetDefaultMemberAccessibility();
        var eventAccessibility = AccessibilityUtilities.DetermineAccessibility(modifiers, defaultAccessibility);
        var explicitInterfaceSpecifier = eventDecl.ExplicitInterfaceSpecifier;
        var identifierToken = ResolveExplicitInterfaceIdentifier(eventDecl.Identifier, explicitInterfaceSpecifier);
        var eventName = identifierToken.ValueText;
        var location = identifierToken.GetLocation();
        ReportMemberNameMatchesContainingTypeIfNeeded(eventName, location);
        var metadataName = eventName;
        NamedTypeSymbol? explicitInterfaceType = null;
        string? explicitInterfaceMetadataName = null;
        EventSymbol? explicitInterfaceEvent = null;

        var isExtensionContainer = IsExtensionContainer;
        var isExtensionMember = isExtensionContainer && !isStatic;

        if (isPartial && _containingType is not SourceNamedTypeSymbol { HasPartialModifier: true })
        {
            _diagnostics.ReportPartialEventRequiresPartialType(
                eventName,
                location);
        }

        if (isExtensionContainer)
        {
            isAbstract = false;
            isVirtual = false;
            isOverride = false;
            isSealed = false;
            eventAccessibility = hasInternalModifier
                ? Accessibility.Internal
                : Accessibility.Public;
        }

        if (isPartial)
        {
            if (isExtensionContainer)
                _diagnostics.ReportModifierNotValidOnMember("partial", "extension event", eventName, location);

            if (_containingType.TypeKind == TypeKind.Interface)
                _diagnostics.ReportModifierNotValidOnMember("partial", "interface event", eventName, location);

            if (explicitInterfaceSpecifier is not null)
                _diagnostics.ReportModifierNotValidOnMember("partial", "explicit interface event", eventName, location);

            if (isAbstract)
                _diagnostics.ReportModifierNotValidOnMember("partial", "abstract event", eventName, location);
        }

        if (explicitInterfaceSpecifier is not null)
        {
            var resolved = ResolveNamedTypeSyntax(this, explicitInterfaceSpecifier.Name);
            if (resolved is NamedTypeSymbol interfaceType && interfaceType.TypeKind == TypeKind.Interface)
            {
                explicitInterfaceType = interfaceType;
                var interfaceMetadataName = GetInterfaceMetadataName(interfaceType);
                metadataName = $"{interfaceMetadataName}.{eventName}";
                explicitInterfaceMetadataName = interfaceMetadataName;
                eventAccessibility = Accessibility.Private;

                if (!ImplementsInterface(interfaceType))
                {
                    _diagnostics.ReportContainingTypeDoesNotImplementInterface(
                        _containingType.Name,
                        interfaceType.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat),
                        explicitInterfaceSpecifier.Name.GetLocation());
                }

                explicitInterfaceEvent = FindExplicitInterfaceEventImplementation(interfaceType, eventName, eventType);

                if (explicitInterfaceEvent is null)
                {
                    _diagnostics.ReportExplicitInterfaceMemberNotFound(
                        interfaceType.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat),
                        eventName,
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
            eventName,
            location);

        ValidateInheritanceModifiers(
            ref isAbstract,
            ref isVirtual,
            isOverride,
            ref isSealed,
            isStatic,
            eventName,
            location);

        ValidateAbstractMemberInNonAbstractType(isAbstract, eventName, location);

        if (isSealed && !isOverride && _containingType.TypeKind != TypeKind.Interface)
        {
            _diagnostics.ReportSealedMemberMustOverride(eventName, location);
            isSealed = false;
        }

        if (isStatic && (isVirtual || isOverride))
        {
            if (isVirtual)
                _diagnostics.ReportStaticMemberCannotBeVirtualOrOverride(eventName, "virtual", location);
            if (isOverride)
                _diagnostics.ReportStaticMemberCannotBeVirtualOrOverride(eventName, "override", location);

            isVirtual = false;
            isOverride = false;
            isSealed = false;
        }

        if (isVirtual && !isOverride && _containingType.IsClosed && _containingType.TypeKind != TypeKind.Interface)
        {
            _diagnostics.ReportVirtualMemberInClosedType(eventName, _containingType.Name, location);
            isVirtual = false;
        }

        var memberName = GetMemberDisplayName(eventName);
        ValidateTypeAccessibility(
            eventType,
            eventAccessibility,
            "event",
            memberName,
            "event",
            eventDecl.Type.Type.GetLocation());

        TypeSymbol? receiverType = null;
        if (isExtensionMember)
            receiverType = GetExtensionReceiverType();

        if (receiverType is not null && _extensionReceiverTypeSyntax is not null)
        {
            ValidateTypeAccessibility(
                receiverType,
                eventAccessibility,
                "event",
                memberName,
                "receiver",
                _extensionReceiverTypeSyntax.GetLocation());
        }

        var hasBody = false;
        var allBodies = eventDecl.AccessorList is not null;
        if (eventDecl.AccessorList is { } list)
        {
            foreach (var accessor in list.Accessors)
            {
                var body = accessor.Body is not null || accessor.ExpressionBody is not null;
                hasBody |= body;
                allBodies &= body;
            }
        }

        if (_containingType.TypeKind == TypeKind.Interface && explicitInterfaceType is null)
        {
            isAbstract |= !allBodies && !isStatic;
            ValidateInterfaceMemberAccessibility(eventAccessibility, allBodies,
                isStatic, isAbstract, ref isVirtual, isSealed, eventName, location);
        }

        // Reuse a complementary part before constructing its accessors. Their value
        // parameters and body binders must belong to the published methods.
        SourceEventSymbol? eventSymbol = null;
        if (!isExtensionContainer && explicitInterfaceType is null &&
            Compilation.TryGetEventSymbol(eventDecl, out var registered) &&
            registered is SourceEventSymbol existing && ReferenceEquals(existing.ContainingType, _containingType) &&
            SymbolEqualityComparer.Default.Equals(existing.Type, eventType))
            eventSymbol = existing;

        foreach (var member in _containingType.GetMembers(eventName))
        {
            if (member is not EventSymbol other || ReferenceEquals(other, eventSymbol) ||
                other.IsStatic != isStatic || other.MetadataName != metadataName ||
                !TypesMatchForExplicitImplementation(other.Type, eventType) || IsSameEffectiveDeclaration(other, eventDecl))
                continue;

            if (isPartial && eventSymbol is null && other is SourceEventSymbol { IsPartialMember: true } part &&
                !(hasBody ? part.HasPartialImplementation : part.HasPartialDefinition))
            {
                eventSymbol = part;
                part.AddDeclaration(eventDecl.GetLocation(), eventDecl.GetReference(), preferAsPrimary: hasBody);
            }
            else
            {
                _diagnostics.ReportTypeAlreadyDefinesMember(_containingType.Name, eventName, location);
            }
            break;
        }

        eventSymbol ??= new SourceEventSymbol(eventName, eventType, _containingType, _containingType,
            CurrentNamespace!.AsSourceNamespace(), [eventDecl.GetLocation()], [eventDecl.GetReference()],
            isStatic: isStatic, metadataName: metadataName, declaredAccessibility: eventAccessibility);

        if (isExtensionMember)
            eventSymbol.MarkDeclaredInExtension(receiverType);

        if (isPartial)
        {
            SemanticModel.RegisterEventSymbol(eventDecl, eventSymbol);
            if (hasBody)
                eventSymbol.MarkAsPartialImplementation();
            else
                eventSymbol.MarkAsPartialDefinition();
        }
        else if (!hasBody && !isExtensionContainer && _containingType.TypeKind != TypeKind.Interface &&
            eventSymbol.BackingField is null)
        {
            eventSymbol.SetBackingField(new SourceFieldSymbol(
                $"<{eventSymbol.Name}>k__BackingField", eventType, isStatic, true, false, null,
                _containingType, _containingType, CurrentNamespace!.AsSourceNamespace(),
                [eventDecl.GetLocation()], [eventDecl.GetReference()], declaredAccessibility: Accessibility.Private));
        }

        EventSymbol? overridden = null;
        if (isOverride)
        {
            var candidate = FindEventOverrideCandidate(eventName, eventType, isStatic);
            if (candidate?.AddMethod is not { IsVirtual: true })
                _diagnostics.ReportOverrideMemberNotFound(eventName, "event", location);
            else if (candidate.AddMethod.IsFinal)
                _diagnostics.ReportCannotOverrideSealedMember(eventName, candidate.Name, location);
            else if (candidate.RemoveMethod is not { IsVirtual: true })
                _diagnostics.ReportOverrideMemberNotFound(eventName, "event", location);
            else if (candidate.RemoveMethod.IsFinal)
                _diagnostics.ReportCannotOverrideSealedMember(eventName, candidate.Name, location);
            else
                overridden = candidate;

            isVirtual = overridden is not null;
            isSealed &= isVirtual;
        }
        else if (explicitInterfaceType is null && !isExtensionContainer && !hasNewModifier)
        {
            var hidden = FindEventOverrideCandidate(eventName, eventType, isStatic);
            ReportMemberHidingIfNeeded(hidden, eventName, hasNewModifier, location);
        }

        var binders = new Dictionary<AccessorDeclarationSyntax, Binder>();
        SourceMethodSymbol? addMethod = null;
        SourceMethodSymbol? removeMethod = null;
        var prefix = explicitInterfaceMetadataName is null ? string.Empty : explicitInterfaceMetadataName + ".";
        if (eventDecl.AccessorList is { } accessorList)
        {
            foreach (var accessor in accessorList.Accessors)
            {
                var isAdd = accessor.Kind == SyntaxKind.AddAccessorDeclaration;
                if (!isAdd && accessor.Kind != SyntaxKind.RemoveAccessorDeclaration)
                    continue;

                var method = BindEventAccessor(eventSymbol, accessor, isAdd, prefix, isVirtual, isSealed, isAbstract,
                    overridden, explicitInterfaceType, explicitInterfaceEvent, location, binders);
                if (isAdd)
                    addMethod = method;
                else
                    removeMethod = method;
            }
        }
        else
        {
            addMethod = BindEventAccessor(eventSymbol, eventDecl, true, prefix, isVirtual, isSealed, isAbstract,
                overridden, explicitInterfaceType, explicitInterfaceEvent, location, binders);
            removeMethod = BindEventAccessor(eventSymbol, eventDecl, false, prefix, isVirtual, isSealed, isAbstract,
                overridden, explicitInterfaceType, explicitInterfaceEvent, location, binders);
        }

        eventSymbol.SetAccessors(addMethod, removeMethod);
        return binders;
    }

    private SourceMethodSymbol BindEventAccessor(SourceEventSymbol owner, SyntaxNode syntax, bool isAdd,
        string prefix, bool isVirtual, bool isSealed, bool isAbstract, EventSymbol? overridden,
        NamedTypeSymbol? interfaceType, EventSymbol? interfaceEvent, Location location,
        Dictionary<AccessorDeclarationSyntax, Binder> binders)
    {
        var accessor = syntax as AccessorDeclarationSyntax;
        var name = prefix + (isAdd ? "add_" : "remove_") + owner.Name;
        var inherited = isAdd ? overridden?.AddMethod : overridden?.RemoveMethod;
        var sealedAccessor = isSealed && (inherited is not null || _containingType.TypeKind == TypeKind.Interface);
        var hasBody = accessor?.Body is not null || accessor?.ExpressionBody is not null;
        if (isAbstract && hasBody)
            _diagnostics.ReportAbstractMemberCannotHaveBody(name, location);

        var sourceNamespace = CurrentNamespace!.AsSourceNamespace();
        var method = (isAdd ? owner.AddMethod : owner.RemoveMethod) as SourceMethodSymbol;
        if (method is null)
        {
            method = new SourceMethodSymbol(name, Compilation.GetSpecialType(SpecialType.System_Unit),
                ImmutableArray<SourceParameterSymbol>.Empty, owner, _containingType, sourceNamespace,
                [syntax.GetLocation()], [syntax.GetReference()], isStatic: owner.IsStatic || IsExtensionContainer,
                methodKind: isAdd ? MethodKind.EventAdd : MethodKind.EventRemove, isVirtual: isVirtual,
                isOverride: inherited is not null, isSealed: sealedAccessor, isAbstract: isAbstract,
                declaredAccessibility: owner.DeclaredAccessibility);
        }
        else
        {
            if (owner.IsPartialMember && !IsSameEffectiveDeclaration(method, syntax))
                method.AddDeclaration(syntax.GetLocation(), syntax.GetReference(), preferAsPrimary: hasBody);

            if (!hasBody && owner.HasPartialImplementation)
                return method;

            method.UpdateModifiers(isVirtual, inherited is not null, sealedAccessor, isAbstract);
        }

        MethodBinder? binder = null;
        var value = new SourceParameterSymbol("value", owner.Type, method, _containingType, sourceNamespace,
            [syntax.GetLocation()], [syntax.GetReference()]);
        if (owner.IsDeclaredInExtension && _extensionReceiverTypeSyntax is { } receiverSyntax)
        {
            method.MarkDeclaredInExtension();
            var typeParameters = CreateExtensionTypeParameters(method);
            if (!typeParameters.IsDefaultOrEmpty)
                method.SetTypeParameters(typeParameters);

            binder = new MethodBinder(method, this);
            var receiverType = ResolveTypeSyntaxForSignature(binder, receiverSyntax, RefKind.None);
            var receiver = new SourceParameterSymbol("self", receiverType, method, _containingType, sourceNamespace,
                [receiverSyntax.GetLocation()], [receiverSyntax.GetReference()]);
            method.SetParameters(ImmutableArray.Create(receiver, value));
        }
        else
        {
            method.SetParameters(ImmutableArray.Create(value));
        }

        if (interfaceType is not null && interfaceEvent is not null)
        {
            var slot = isAdd ? interfaceEvent.AddMethod : interfaceEvent.RemoveMethod;
            if (slot is not null)
                method.SetExplicitInterfaceImplementations(ImmutableArray.Create(slot));
            else if (accessor is not null)
                _diagnostics.ReportExplicitInterfaceMemberNotFound(
                    interfaceType.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat),
                    owner.Name, accessor.Keyword.GetLocation());
        }

        if (inherited is not null)
            method.SetOverriddenMethod(inherited);

        method.MarkSignatureBindingComplete();
        if (accessor is not null)
            binders[accessor] = new MethodBodyBinder(method, binder ?? new MethodBinder(method, this));

        return method;
    }

    private EventSymbol? FindEventOverrideCandidate(string name, TypeSymbol eventType, bool isStatic)
    {
        var type = StripNullableReference(eventType);
        for (var baseType = _containingType.BaseType; baseType is not null; baseType = baseType.BaseType)
        {
            SemanticModel.TryEnsureSourceTypeMemberSignatureDeclared(baseType, name, out var lookupType);
            foreach (var member in lookupType.GetMembers(name))
            {
                if (member is EventSymbol candidate && candidate.IsStatic == isStatic &&
                    AccessibilityUtilities.IsAccessible(candidate, _containingType) &&
                    SymbolEqualityComparer.Default.Equals(StripNullableReference(candidate.Type), type))
                    return candidate;
            }
        }

        return null;
    }
}
