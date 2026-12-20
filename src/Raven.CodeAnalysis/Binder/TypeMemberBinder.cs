using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal partial class TypeMemberBinder : Binder
{
    private readonly NamedTypeSymbol _containingType;
    private readonly TypeSyntax? _extensionReceiverTypeSyntax;

    public TypeMemberBinder(Binder parent, NamedTypeSymbol containingType, TypeSyntax? extensionReceiverTypeSyntax = null)
        : base(parent, parent.Diagnostics)
    {
        _containingType = containingType;
        _extensionReceiverTypeSyntax = extensionReceiverTypeSyntax;
    }

    public override Symbol ContainingSymbol => _containingType;
    internal NamedTypeSymbol ContainingTypeSymbol => _containingType;

    public override Symbol? LookupSymbol(string name)
        => LookupSymbols(name).FirstOrDefault();

    public override IEnumerable<Symbol> LookupSymbols(string name)
        => TypeScopeLookup.Members(this, _containingType, name, includeParent: true);

    public override TypeSymbol? LookupType(string name)
        => TypeScopeLookup.LocalType(_containingType, name)
            ?? base.LookupType(name);

    private bool IsSameEffectiveDeclaration(Symbol symbol, SyntaxNode currentDeclaration)
    {
        if (SymbolDeclarationUtilities.HasDeclaringSyntax(symbol, currentDeclaration))
            return true;

        foreach (var reference in symbol.DeclaringSyntaxReferences)
        {
            var declaringSyntax = reference.GetSyntax();
            if (SemanticModel.TryGetMacroReplacementSyntax(declaringSyntax, out var replacement) &&
                ReferenceEquals(replacement, currentDeclaration))
            {
                return true;
            }
        }

        return false;
    }

    private SourcePropertySymbol? TryGetExistingEffectivePropertySymbol(
        string propertyName,
        bool isStatic,
        PropertyDeclarationSyntax propertyDeclaration)
        => _containingType.GetMembers(propertyName)
            .OfType<SourcePropertySymbol>()
            .FirstOrDefault(property =>
                property.IsStatic == isStatic &&
                !property.IsIndexer &&
                IsSameEffectiveDeclaration(property, propertyDeclaration));

    public Dictionary<SyntaxNode, Binder> BindIndexerDeclaration(IndexerDeclarationSyntax indexerDecl)
    {
        ReportPartialModifierNotSupported(indexerDecl.Modifiers, "indexer", "Item");
        var propertyType = ResolveTypeSyntaxForSignature(this, indexerDecl.Type.Type, RefKind.None);
        propertyType = EnsureTypeValidForStorageLocation(propertyType, indexerDecl.Type.Type.GetLocation());
        var modifiers = indexerDecl.Modifiers;
        if (!IsExtensionContainer)
            ReportOpenMemberModifier(modifiers, "indexer", "Item");
        ReportRedundantPublicModifierIfNeeded(modifiers);
        var hasStaticModifier = modifiers.Any(m => m.Kind == SyntaxKind.StaticKeyword);
        var isStatic = hasStaticModifier;
        var isAbstract = modifiers.Any(m => m.Kind == SyntaxKind.AbstractKeyword)
            || _containingType.TypeKind == TypeKind.Interface && indexerDecl.ExpressionBody is null
                && indexerDecl.AccessorList is { } interfaceAccessors
                && interfaceAccessors.Accessors.All(a => a.Body is null && a.ExpressionBody is null);
        var isVirtual = modifiers.Any(m => m.Kind == SyntaxKind.VirtualKeyword);
        var isOverride = modifiers.Any(m => m.Kind == SyntaxKind.OverrideKeyword);
        var isSealed = modifiers.Any(m => m.Kind is SyntaxKind.SealedKeyword or SyntaxKind.FinalKeyword);
        var hasNewModifier = modifiers.Any(m => m.Kind == SyntaxKind.NewKeyword);
        var defaultAccessibility = GetDefaultMemberAccessibility();
        var indexerAccessibility = AccessibilityUtilities.DetermineAccessibility(modifiers, defaultAccessibility);
        var explicitInterfaceSpecifier = indexerDecl.ExplicitInterfaceSpecifier;
        var identifierToken = ResolveExplicitInterfaceIdentifier(indexerDecl.Identifier, explicitInterfaceSpecifier);

        var isExtensionContainer = IsExtensionContainer;
        var isExtensionMember = isExtensionContainer && !hasStaticModifier;

        TypeSymbol? receiverType = null;
        if (isExtensionMember)
            receiverType = GetExtensionReceiverType();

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
            indexerAccessibility = modifiers.Any(m => m.Kind == SyntaxKind.InternalKeyword)
                ? Accessibility.Internal
                : Accessibility.Public;

            if (isExtensionMember)
                isStatic = false;
        }

        var indexerParametersBuilder = new List<(ParameterSyntax Syntax, TypeSymbol Type, RefKind RefKind, bool IsMutable, bool IsVarParams, bool HasDefaultValue, object? DefaultValue)>();
        var seenOptionalParameter = false;
        foreach (var p in indexerDecl.ParameterList.Parameters)
        {
            var typeSyntax = p.TypeAnnotation?.Type;
            if (typeSyntax is null)
                _diagnostics.ReportParameterTypeAnnotationRequired(p.Identifier.ValueText, p.Identifier.GetLocation());

            ReportParameterModifierByRefTypeConflictIfNeeded(p);
            var refKind = ParameterSyntaxUtilities.GetRefKind(p);

            var type = typeSyntax is null
                ? Compilation.ErrorTypeSymbol
                : ResolveParameterTypeSyntaxForSignature(this, typeSyntax, refKind);
            type = VariadicParameters.Normalize(
                Compilation,
                p,
                type,
                p.Identifier.ValueText,
                _diagnostics,
                out var isVarParams);

            var defaultResult = ParameterDefaults.Process(
                p,
                type,
                p.Identifier.ValueText,
                _diagnostics,
                ref seenOptionalParameter, context: this);

            if (p.BindingKeyword.Kind is SyntaxKind.LetKeyword or SyntaxKind.ValKeyword or SyntaxKind.VarKeyword)
            {
                _diagnostics.ReportParameterBindingKeywordNotAllowed(
                    p.BindingKeyword.Text,
                    p.Identifier.ValueText,
                    p.BindingKeyword.GetLocation());
            }

            var isMutable = refKind is RefKind.Ref or RefKind.Out;

            indexerParametersBuilder.Add((p, type, refKind, isMutable, isVarParams, defaultResult.HasExplicitDefaultValue, defaultResult.ExplicitDefaultValue));
        }

        var indexerParameters = indexerParametersBuilder.ToArray();

        var overrideParameters = indexerParameters.Select(p => (p.Type, p.RefKind)).ToArray();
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
                    parameters: overrideParameters);

                if (explicitInterfaceProperty is null)
                {
                    _diagnostics.ReportExplicitInterfaceMemberNotFound(
                        interfaceType.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat),
                        "Item",
                        identifierToken.GetLocation());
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
            identifierToken.GetLocation());

        ValidateInheritanceModifiers(
            ref isAbstract,
            ref isVirtual,
            isOverride,
            ref isSealed,
            isStatic,
            "Item",
            identifierToken.GetLocation());

        ValidateAbstractMemberInNonAbstractType(isAbstract, "Item", identifierToken.GetLocation());

        if (isSealed && !isOverride && _containingType.TypeKind != TypeKind.Interface)
        {
            _diagnostics.ReportSealedMemberMustOverride("Item", identifierToken.GetLocation());
            isSealed = false;
        }

        if (isStatic && (isVirtual || isOverride))
        {
            if (isVirtual)
                _diagnostics.ReportStaticMemberCannotBeVirtualOrOverride("Item", "virtual", identifierToken.GetLocation());
            if (isOverride)
                _diagnostics.ReportStaticMemberCannotBeVirtualOrOverride("Item", "override", identifierToken.GetLocation());

            isVirtual = false;
            isOverride = false;
            isSealed = false;
        }

        if (isVirtual && !isOverride && _containingType.IsClosed && _containingType.TypeKind != TypeKind.Interface)
        {
            _diagnostics.ReportVirtualMemberInClosedType("Item", _containingType.Name, identifierToken.GetLocation());
            isVirtual = false;
        }

        if (explicitInterfaceType is null)
            ValidateInterfaceMemberAccessibility(indexerAccessibility,
                indexerDecl.ExpressionBody is not null || indexerDecl.AccessorList is { } indexerAccessors &&
                    indexerAccessors.Accessors.All(a => a.Body is not null || a.ExpressionBody is not null),
                isStatic, isAbstract, ref isVirtual, isSealed, "Item", identifierToken.GetLocation());

        ValidateTypeAccessibility(
            propertyType,
            indexerAccessibility,
            "indexer",
            GetMemberDisplayName("Item"),
            "indexer",
            indexerDecl.Type.Type.GetLocation());

        if (receiverType is not null && _extensionReceiverTypeSyntax is not null)
        {
            ValidateTypeAccessibility(
                receiverType,
                indexerAccessibility,
                "indexer",
                GetMemberDisplayName("Item"),
                "receiver",
                _extensionReceiverTypeSyntax.GetLocation());
        }

        foreach (var parameter in indexerParameters)
        {
            ValidateTypeAccessibility(
                parameter.Type,
                indexerAccessibility,
                "indexer",
                GetMemberDisplayName("Item"),
                $"parameter '{parameter.Syntax.Identifier.ValueText}'",
                parameter.Syntax.TypeAnnotation?.Type.GetLocation() ?? parameter.Syntax.Identifier.GetLocation());
        }

        PropertySymbol propertySymbol = isExtensionMember
            ? new SynthesizedExtensionPropertySymbol(_containingType, [indexerDecl.GetLocation()], [indexerDecl.GetReference()], name: "Item", declaredType: propertyType)
            : new SourcePropertySymbol(
            "Item",
            propertyType,
            _containingType,
            _containingType,
            CurrentNamespace!.AsSourceNamespace(),
            [indexerDecl.GetLocation()],
            [indexerDecl.GetReference()],
            isIndexer: true,
            isStatic: isStatic,
            metadataName: metadataName,
            declaredAccessibility: indexerAccessibility);

        if (explicitInterfaceProperty is not null && propertySymbol is SourcePropertySymbol sourceIndexer)
            sourceIndexer.SetExplicitInterfaceImplementations(ImmutableArray.Create(explicitInterfaceProperty));

        var binders = new Dictionary<SyntaxNode, Binder>();

        var hasGetter = indexerDecl.AccessorList?.Accessors.Any(a => a.Kind == SyntaxKind.GetAccessorDeclaration)
            ?? indexerDecl.ExpressionBody is not null;
        var hasSetter = indexerDecl.AccessorList?.Accessors.Any(a =>
            a.Kind == SyntaxKind.SetAccessorDeclaration ||
            a.Kind == SyntaxKind.InitAccessorDeclaration) ?? false;

        bool? declaredMutable = indexerDecl.BindingKeyword.Kind switch
        {
            SyntaxKind.VarKeyword => true,
            SyntaxKind.ValKeyword => false,
            _ => null,
        };

        if (declaredMutable == true && !hasSetter)
        {
            _diagnostics.ReportVarPropertyRequiresWritableShape(
                "indexer",
                indexerDecl.BindingKeyword.GetLocation());
        }

        MethodSymbol? overriddenGetter = null;
        MethodSymbol? overriddenSetter = null;

        if (isOverride)
        {
            var candidate = FindPropertyOverrideCandidate(
                SemanticModel, _containingType.BaseType, "Item", propertyType, isStatic, isIndexer: true,
                overrideParameters, readOnlyOverride: hasGetter && !hasSetter);
            bool overrideValid = true;

            if (candidate is null)
            {
                _diagnostics.ReportOverrideMemberNotFound("Item", "indexer", identifierToken.GetLocation());
                overrideValid = false;
            }
            else
            {
                if (hasGetter)
                {
                    if (candidate.GetMethod is null || !candidate.GetMethod.IsVirtual)
                    {
                        _diagnostics.ReportOverrideMemberNotFound("Item", "indexer", identifierToken.GetLocation());
                        overrideValid = false;
                    }
                    else if (candidate.GetMethod.IsFinal)
                    {
                        _diagnostics.ReportCannotOverrideSealedMember("Item", candidate.Name, identifierToken.GetLocation());
                        overrideValid = false;
                    }
                    else
                    {
                        overriddenGetter = candidate.GetMethod;
                    }
                }

                if (overrideValid && hasSetter)
                {
                    if (candidate.SetMethod is null || !candidate.SetMethod.IsVirtual)
                    {
                        _diagnostics.ReportOverrideMemberNotFound("Item", "indexer", identifierToken.GetLocation());
                        overrideValid = false;
                    }
                    else if (candidate.SetMethod.IsFinal)
                    {
                        _diagnostics.ReportCannotOverrideSealedMember("Item", candidate.Name, identifierToken.GetLocation());
                        overrideValid = false;
                    }
                    else
                    {
                        overriddenSetter = candidate.SetMethod;
                    }
                }
            }

            if (!overrideValid)
            {
                isOverride = false;
                isVirtual = false;
                isSealed = false;
            }
            else
            {
                isVirtual = true;
            }
        }

        if (explicitInterfaceType is null && !isOverride && !isExtensionContainer)
        {
            var hiddenMember = FindPropertyOverrideCandidate(
                SemanticModel, _containingType.BaseType, "Item", propertyType, isStatic, isIndexer: true, overrideParameters);
            ReportMemberHidingIfNeeded(hiddenMember, "Item", hasNewModifier, identifierToken.GetLocation());
        }

        SourceMethodSymbol? getMethod = null;
        SourceMethodSymbol? setMethod = null;
        var explicitIndexerAccessorPrefix = explicitInterfaceMetadataName is not null
            ? explicitInterfaceMetadataName + "."
            : string.Empty;

        if (isAbstract && indexerDecl.ExpressionBody is not null)
        {
            _diagnostics.ReportAbstractMemberCannotHaveBody("Item", identifierToken.GetLocation());
        }

        if (indexerDecl.AccessorList is not null)
        {
            static int GetAccessibilityRank(Accessibility accessibility)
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

            static bool IsLessAccessible(Accessibility candidate, Accessibility baseline)
                => GetAccessibilityRank(candidate) < GetAccessibilityRank(baseline);

            Accessibility? getterAccessibility = null;
            var writableAccessorInfo = new List<(Accessibility Accessibility, SyntaxToken Keyword)>();

            foreach (var accessor in indexerDecl.AccessorList.Accessors)
            {
                bool isGet = accessor.Kind == SyntaxKind.GetAccessorDeclaration;
                bool isSet = accessor.Kind == SyntaxKind.SetAccessorDeclaration;
                bool isInit = accessor.Kind == SyntaxKind.InitAccessorDeclaration;

                if (!isGet && !isSet && !isInit)
                    continue;

                var accessorAccessibility = explicitInterfaceType is not null
                    ? Accessibility.Private
                    : AccessibilityUtilities.DetermineAccessibility(accessor.Modifiers, indexerAccessibility);

                if (isGet)
                    getterAccessibility ??= accessorAccessibility;
                else if (isSet)
                    writableAccessorInfo.Add((accessorAccessibility, accessor.Keyword));

                var returnType = isGet ? propertyType : Compilation.GetSpecialType(SpecialType.System_Unit);
                var name = explicitIndexerAccessorPrefix + (isGet ? "get_" : "set_") + propertySymbol.Name;

                var accessorOverride = isOverride && (isGet ? overriddenGetter is not null : overriddenSetter is not null);
                var accessorVirtual = accessorOverride || isVirtual;
                var accessorSealed = isSealed && (accessorOverride || _containingType.TypeKind == TypeKind.Interface);

                if (_containingType.TypeKind == TypeKind.Interface && explicitInterfaceType is null && accessorAccessibility == Accessibility.Private)
                {
                    // A private accessor does not inherit its property's implicit virtualness.
                    accessorVirtual = false;
                    ValidateInterfaceMemberAccessibility(accessorAccessibility,
                        accessor.Body is not null || accessor.ExpressionBody is not null,
                        isStatic, isAbstract, ref accessorVirtual, accessorSealed, name, accessor.GetLocation());
                }

                var isAsync = accessor.Modifiers.Any(m => m.Kind == SyntaxKind.AsyncKeyword);

                var propertyTypeSyntax = indexerDecl.Type?.Type;
                var requiresAsyncReturnTypeDiagnostic = isGet && isAsync && propertyTypeSyntax is not null &&
                    (!IsValidAsyncReturnType(propertyType) || propertyType.TypeKind == TypeKind.Error);

                if (requiresAsyncReturnTypeDiagnostic)
                {
                    var display = propertyType.TypeKind == TypeKind.Error
                        ? propertyTypeSyntax.ToString()
                        : propertyType.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat);
                    var suggestedReturnType = AsyncReturnTypeUtilities.GetSuggestedAsyncReturnTypeDisplay(Compilation, propertyType);
                    _diagnostics.ReportAsyncReturnTypeMustBeTaskLike(display, suggestedReturnType, propertyTypeSyntax.GetLocation());
                }


                if (isAbstract && (accessor.Body is not null || accessor.ExpressionBody is not null))
                {
                    _diagnostics.ReportAbstractMemberCannotHaveBody(name, identifierToken.GetLocation());
                }

                var methodSymbol = new SourceMethodSymbol(
                    name,
                    returnType,
                    ImmutableArray<SourceParameterSymbol>.Empty,
                    propertySymbol,
                    _containingType,
                    CurrentNamespace!.AsSourceNamespace(),
                    [accessor.GetLocation()],
                    [accessor.GetReference()],
                    isStatic: isStatic || isExtensionContainer,
                    methodKind: isGet ? MethodKind.PropertyGet : (isInit ? MethodKind.InitOnly : MethodKind.PropertySet),
                    isAsync: isAsync,
                    isVirtual: accessorVirtual,
                    isOverride: accessorOverride,
                    isSealed: accessorSealed,
                    isAbstract: isAbstract,
                    declaredAccessibility: accessorAccessibility);

                MethodBinder? extensionBinder = null;
                Binder.TypeResolutionOptions? extensionOptions = null;
                if (isExtensionMember)
                {
                    methodSymbol.MarkDeclaredInExtension();
                    methodSymbol.SetTypeParameters(CreateExtensionTypeParameters(methodSymbol));
                    var substitutions = methodSymbol.TypeParameters.ToDictionary(p => p.Name, p => (TypeSymbol)p);
                    extensionOptions = new Binder.TypeResolutionOptions { TypeParameterSubstitutions = substitutions, SubstitutionPrecedence = Binder.SubstitutionPrecedence.OptionsWin };
                    extensionBinder = new MethodBinder(methodSymbol, this);
                    extensionBinder.EnsureTypeParameterConstraintTypesResolved(methodSymbol.TypeParameters);
                    var resultType = ResolveTypeSyntaxForSignature(extensionBinder, indexerDecl.Type.Type, RefKind.None, extensionOptions);
                    methodSymbol.SetReturnType(isGet ? resultType : Compilation.GetSpecialType(SpecialType.System_Unit));
                }
                var parameters = new List<SourceParameterSymbol>();
                if (extensionBinder is not null)
                {
                    parameters.Add(new SourceParameterSymbol("self",
                        ResolveExtensionReceiverTypeForMember(extensionBinder, methodSymbol.TypeParameters, extensionOptions),
                        methodSymbol, _containingType, CurrentNamespace!.AsSourceNamespace(),
                        [_extensionReceiverTypeSyntax!.GetLocation()], [_extensionReceiverTypeSyntax.GetReference()]));
                }
                foreach (var param in indexerParameters)
                {
                    parameters.Add(new SourceParameterSymbol(
                        param.Syntax.Identifier.ValueText,
                        extensionBinder is not null && param.Syntax.TypeAnnotation is { } annotation
                            ? ResolveTypeSyntaxForSignature(extensionBinder, annotation.Type, param.RefKind, extensionOptions)
                            : param.Type,
                        methodSymbol,
                        _containingType,
                        CurrentNamespace!.AsSourceNamespace(),
                        [param.Syntax.GetLocation()],
                        [param.Syntax.GetReference()],
                        param.RefKind,
                        param.HasDefaultValue,
                        param.DefaultValue,
                        param.IsMutable,
                        param.IsVarParams,
                        ParameterSyntaxUtilities.GetScopedKind(param.Syntax, param.Type, _diagnostics)));
                }
                if (!isGet)
                {
                    parameters.Add(new SourceParameterSymbol(
                        "value",
                        extensionBinder is null ? propertyType : ResolveTypeSyntaxForSignature(extensionBinder, indexerDecl.Type.Type, RefKind.None, extensionOptions),
                        methodSymbol,
                        _containingType,
                        CurrentNamespace!.AsSourceNamespace(),
                        [accessor.GetLocation()],
                        [accessor.GetReference()]));
                }
                methodSymbol.SetParameters(parameters);

                var scopedContractAccessor = explicitInterfaceProperty is not null
                    ? isGet
                        ? explicitInterfaceProperty.GetMethod
                        : explicitInterfaceProperty.SetMethod
                    : accessorOverride
                        ? isGet
                            ? overriddenGetter
                            : overriddenSetter
                        : null;
                if (scopedContractAccessor is not null)
                {
                    RefSafetyContractAnalyzer.ReportWeakenedParameterContracts(
                        scopedContractAccessor,
                        methodSymbol,
                        indexerDecl.ParameterList.Parameters,
                        _diagnostics);
                }

                if (explicitInterfaceType is not null && explicitInterfaceProperty is not null)
                {
                    var interfaceAccessor = isGet
                        ? explicitInterfaceProperty.GetMethod
                        : explicitInterfaceProperty.SetMethod;

                    if (interfaceAccessor is not null)
                    {
                        methodSymbol.SetExplicitInterfaceImplementations(ImmutableArray.Create(interfaceAccessor));
                    }
                    else
                    {
                        _diagnostics.ReportExplicitInterfaceMemberNotFound(
                            explicitInterfaceType.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat),
                            "Item",
                            accessor.Keyword.GetLocation());
                    }
                }

                if (accessorOverride)
                {
                    var overriddenMethod = isGet ? overriddenGetter : overriddenSetter;
                    if (overriddenMethod is not null)
                        methodSymbol.SetOverriddenMethod(overriddenMethod);
                }

                var binder = new MethodBinder(methodSymbol, this);
                var bodyBinder = new MethodBodyBinder(methodSymbol, binder);
                binders[accessor] = bodyBinder;

                if (isGet)
                    getMethod = methodSymbol;
                else
                    setMethod = methodSymbol;
            }

            if (declaredMutable == false)
            {
                var effectiveGetterAccessibility = getterAccessibility ?? indexerAccessibility;
                foreach (var writableAccessor in writableAccessorInfo)
                {
                    if (IsLessAccessible(writableAccessor.Accessibility, effectiveGetterAccessibility))
                        continue;

                    _diagnostics.ReportValPropertyCannotDeclareWritableAccessor(
                        "indexer",
                        writableAccessor.Keyword.Text,
                        writableAccessor.Keyword.GetLocation());
                }
            }
        }
        else if (indexerDecl.ExpressionBody is not null)
        {
            var name = explicitIndexerAccessorPrefix + "get_" + propertySymbol.Name;
            var accessorOverride = isOverride && overriddenGetter is not null;
            var accessorVirtual = accessorOverride || isVirtual;
            var accessorSealed = isSealed && (accessorOverride || _containingType.TypeKind == TypeKind.Interface);

            var methodSymbol = new SourceMethodSymbol(
                name,
                propertyType,
                ImmutableArray<SourceParameterSymbol>.Empty,
                propertySymbol,
                _containingType,
                CurrentNamespace!.AsSourceNamespace(),
                [indexerDecl.GetLocation()],
                [indexerDecl.GetReference()],
                isStatic: isStatic || isExtensionContainer,
                methodKind: MethodKind.PropertyGet,
                isAsync: false,
                isVirtual: accessorVirtual,
                isOverride: accessorOverride,
                isSealed: accessorSealed,
                isAbstract: isAbstract,
                declaredAccessibility: indexerAccessibility);

            if (isExtensionMember)
                methodSymbol.MarkDeclaredInExtension();

            if (isExtensionMember)
            {
                var extensionTypeParameters = CreateExtensionTypeParameters(methodSymbol);
                if (!extensionTypeParameters.IsDefaultOrEmpty)
                    methodSymbol.SetTypeParameters(extensionTypeParameters);
            }

            Binder.TypeResolutionOptions? extensionOptions = null;
            MethodBinder? binder = null;
            TypeSymbol? receiverTypeForAccessor = receiverType;
            if (isExtensionMember && _extensionReceiverTypeSyntax is not null)
            {
                binder = new MethodBinder(methodSymbol, this);
                extensionOptions = new Binder.TypeResolutionOptions
                {
                    TypeParameterSubstitutions = methodSymbol.TypeParameters.ToDictionary(p => p.Name, p => (TypeSymbol)p),
                    SubstitutionPrecedence = Binder.SubstitutionPrecedence.OptionsWin
                };
                receiverTypeForAccessor = ResolveExtensionReceiverTypeForMember(binder, methodSymbol.TypeParameters, extensionOptions);
                methodSymbol.SetReturnType(ResolveTypeSyntaxForSignature(binder, indexerDecl.Type.Type, RefKind.None, extensionOptions));
                EnsureTypeParameterConstraintTypesResolved(methodSymbol.TypeParameters);
            }

            var parameters = new List<SourceParameterSymbol>();
            if (isExtensionMember && receiverTypeForAccessor is not null && _extensionReceiverTypeSyntax is not null)
            {
                var receiverNamespace = CurrentNamespace!.AsSourceNamespace();
                var selfParameter = new SourceParameterSymbol(
                    "self",
                    receiverTypeForAccessor,
                    methodSymbol,
                    _containingType,
                    receiverNamespace,
                    [_extensionReceiverTypeSyntax.GetLocation()],
                    [_extensionReceiverTypeSyntax.GetReference()]);
                parameters.Add(selfParameter);
            }

            foreach (var param in indexerParameters)
            {
                parameters.Add(new SourceParameterSymbol(
                    param.Syntax.Identifier.ValueText,
                    binder is not null && param.Syntax.TypeAnnotation is { } annotation
                        ? ResolveTypeSyntaxForSignature(binder, annotation.Type, param.RefKind, extensionOptions)
                        : param.Type,
                    methodSymbol,
                    _containingType,
                    CurrentNamespace!.AsSourceNamespace(),
                    [param.Syntax.GetLocation()],
                    [param.Syntax.GetReference()],
                    param.RefKind,
                    param.HasDefaultValue,
                    param.DefaultValue,
                    param.IsMutable,
                    param.IsVarParams,
                    ParameterSyntaxUtilities.GetScopedKind(param.Syntax, param.Type, _diagnostics)));
            }

            methodSymbol.SetParameters(parameters);
            if (explicitInterfaceType is not null && explicitInterfaceProperty is not null)
            {
                if (explicitInterfaceProperty.GetMethod is { } interfaceGetter)
                    methodSymbol.SetExplicitInterfaceImplementations(ImmutableArray.Create(interfaceGetter));
                else
                    _diagnostics.ReportExplicitInterfaceMemberNotFound(
                        explicitInterfaceType.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat),
                        "Item", identifierToken.GetLocation());
            }

            if (accessorOverride && overriddenGetter is not null)
                methodSymbol.SetOverriddenMethod(overriddenGetter);

            binder ??= new MethodBinder(methodSymbol, this);
            var bodyBinder = new MethodBodyBinder(methodSymbol, binder);
            // Keep the arrow body binder available without binding executable code
            // during signature declaration, just as for property accessors.
            binders[indexerDecl.ExpressionBody] = bodyBinder;

            getMethod = methodSymbol;
        }

        if (propertySymbol is SynthesizedExtensionPropertySymbol extensionProperty)
            extensionProperty.SetAccessors(getMethod, setMethod);
        else ((SourcePropertySymbol)propertySymbol).SetAccessors(getMethod, setMethod);

        return binders;
    }
}
