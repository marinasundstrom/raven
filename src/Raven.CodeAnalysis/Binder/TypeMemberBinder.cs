using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;
using System.Text;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal partial class TypeMemberBinder : Binder
{
    private readonly NamedTypeSymbol _containingType;
    private readonly TypeSyntax? _extensionReceiverTypeSyntax;
    private TypeSymbol? _extensionReceiverType;
    private bool _extensionReceiverTypeComputed;

    private static readonly SymbolDisplayFormat TypeNameDiagnosticFormat =
        SymbolDisplayFormat.MinimallyQualifiedFormat.WithGenericsOptions(
            SymbolDisplayGenericsOptions.IncludeTypeParameters |
            SymbolDisplayGenericsOptions.IncludeVariance);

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
    {
        foreach (var symbol in EnumerateTypeAndBaseMembers(_containingType, name))
            yield return symbol;

        foreach (var symbol in base.LookupSymbols(name))
            yield return symbol;
    }

    public override TypeSymbol? LookupType(string name)
    {
        if (string.Equals(_containingType.Name, name, StringComparison.Ordinal))
            return _containingType;

        var typeParameter = _containingType.TypeParameters.FirstOrDefault(tp => tp.Name == name);
        if (typeParameter is not null)
            return typeParameter;

        var nestedType = _containingType.GetTypeMembers(name).FirstOrDefault();
        if (nestedType is not null)
            return nestedType;

        return base.LookupType(name);
    }

    private bool IsExtensionContainer => _extensionReceiverTypeSyntax is not null && _containingType is SourceNamedTypeSymbol { IsExtensionDeclaration: true };

    private bool IsNamespaceMembersContainer => _containingType is SynthesizedNamespaceMembersClassSymbol;

    private Accessibility GetDefaultMemberAccessibility()
        => IsNamespaceMembersContainer
            ? Accessibility.Internal
            : Accessibility.Public;

    private void ReportRedundantPublicModifierIfNeeded(SyntaxTokenList modifiers)
    {
        foreach (var modifier in modifiers)
        {
            if (modifier.Kind != SyntaxKind.PublicKeyword)
                continue;

            _diagnostics.ReportPublicModifierRedundant(modifier.GetLocation());
            break;
        }
    }

    private void ReportOpenMemberModifier(SyntaxTokenList modifiers, string memberKind, string memberName)
    {
        foreach (var modifier in modifiers)
        {
            if (modifier.IsKind(SyntaxKind.OpenKeyword))
                _diagnostics.ReportModifierNotValidOnMember("open", memberKind, memberName, modifier.GetLocation());
        }
    }

    private ImmutableArray<TypeParameterSymbol> CreateExtensionTypeParameters(SourceMethodSymbol methodSymbol)
    {
        if (!IsExtensionContainer || _containingType.TypeParameters.IsDefaultOrEmpty)
            return ImmutableArray<TypeParameterSymbol>.Empty;

        var builder = ImmutableArray.CreateBuilder<TypeParameterSymbol>(_containingType.TypeParameters.Length);
        var receiverNamespace = CurrentNamespace!.AsSourceNamespace();
        var ordinal = 0;

        foreach (var typeParameter in _containingType.TypeParameters.OfType<SourceTypeParameterSymbol>())
            builder.Add(CloneTypeParameter(typeParameter, methodSymbol, receiverNamespace, ordinal++));

        return builder.ToImmutable();
    }

    private TypeSymbol GetExtensionReceiverType()
    {
        if (!_extensionReceiverTypeComputed)
        {
            _extensionReceiverType = _extensionReceiverTypeSyntax is null
                ? null
                : ResolveTypeSyntaxForSignature(this, _extensionReceiverTypeSyntax, RefKind.None);
            _extensionReceiverTypeComputed = true;
        }

        return _extensionReceiverType ?? Compilation.ErrorTypeSymbol;
    }

    private TypeSymbol ResolveTypeSyntaxForSignature(
        Binder binder,
        TypeSyntax typeSyntax,
        RefKind refKindHint,
        Binder.TypeResolutionOptions? options = null)
    {
        return binder.BindTypeSyntaxAndReport(typeSyntax, options, refKindHint);
    }

    private TypeSymbol ResolveParameterTypeSyntaxForSignature(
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
        ImmutableArray<TypeParameterSymbol> memberTypeParameters,
        IReadOnlyDictionary<string, TypeSymbol>? additionalSubstitutions = null)
    {
        Dictionary<string, TypeSymbol>? map = null;

        void Add(string name, TypeSymbol type, bool overwrite)
        {
            map ??= new Dictionary<string, TypeSymbol>(StringComparer.Ordinal);
            if (overwrite || !map.ContainsKey(name))
                map[name] = type;
        }

        if (!_containingType.TypeParameters.IsDefaultOrEmpty)
        {
            foreach (var typeParameter in _containingType.TypeParameters)
                Add(typeParameter.Name, typeParameter, overwrite: false);
        }

        if (!memberTypeParameters.IsDefaultOrEmpty)
        {
            foreach (var typeParameter in memberTypeParameters)
                Add(typeParameter.Name, typeParameter, overwrite: true);
        }

        if (additionalSubstitutions is not null)
        {
            foreach (var (name, type) in additionalSubstitutions)
                Add(name, type, overwrite: true);
        }

        if (map is null || map.Count == 0)
            return null;

        return new Binder.TypeResolutionOptions
        {
            TypeParameterSubstitutions = map,
            SubstitutionPrecedence = Binder.SubstitutionPrecedence.OptionsWin
        };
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

    private TypeSymbol ResolveExtensionReceiverTypeForMember(
        Binder binder,
        ImmutableArray<TypeParameterSymbol> memberTypeParameters,
        Binder.TypeResolutionOptions? options = null)
    {
        if (_containingType is SourceNamedTypeSymbol { IsExtensionDeclaration: true, ExtensionReceiverType: { } containerReceiver })
            return ProjectContainerTypeParametersToMember(containerReceiver, memberTypeParameters);

        if (_extensionReceiverTypeSyntax is null)
            return Compilation.ErrorTypeSymbol;

        return ResolveTypeSyntaxForSignature(binder, _extensionReceiverTypeSyntax, RefKind.None, options);
    }

    private TypeSymbol ProjectContainerTypeParametersToMember(
        TypeSymbol type,
        ImmutableArray<TypeParameterSymbol> memberTypeParameters)
    {
        var containerTypeParameters = _containingType.TypeParameters;
        if (containerTypeParameters.IsDefaultOrEmpty || memberTypeParameters.IsDefaultOrEmpty)
            return type;

        var map = new Dictionary<TypeParameterSymbol, TypeSymbol>(SymbolEqualityComparer.Default);
        var count = Math.Min(containerTypeParameters.Length, memberTypeParameters.Length);
        for (int i = 0; i < count; i++)
            map[containerTypeParameters[i]] = memberTypeParameters[i];

        return SubstituteTypeParameters(type, map);
    }

    private static TypeSymbol SubstituteTypeParameters(
        TypeSymbol type,
        Dictionary<TypeParameterSymbol, TypeSymbol> map)
    {
        if (map.Count == 0)
            return type;

        if (type is TypeParameterSymbol typeParameter && map.TryGetValue(typeParameter, out var replacement))
            return replacement;

        if (type is NullableTypeSymbol nullableType)
        {
            var underlyingType = SubstituteTypeParameters(nullableType.UnderlyingType, map);
            return SymbolEqualityComparer.Default.Equals(underlyingType, nullableType.UnderlyingType)
                ? type
                : underlyingType.ApplySubstitutedNullability(nullableType);
        }

        if (type is RefTypeSymbol refType)
        {
            var elementType = SubstituteTypeParameters(refType.ElementType, map);
            return SymbolEqualityComparer.Default.Equals(elementType, refType.ElementType)
                ? type
                : new RefTypeSymbol(elementType);
        }

        if (type is AddressTypeSymbolImplementation addressType)
        {
            var referencedType = SubstituteTypeParameters(addressType.ReferencedType, map);
            return SymbolEqualityComparer.Default.Equals(referencedType, addressType.ReferencedType)
                ? type
                : new AddressTypeSymbolImplementation(referencedType);
        }

        if (type is ArrayTypeSymbol arrayType)
        {
            var elementType = SubstituteTypeParameters(arrayType.ElementType, map);
            return SymbolEqualityComparer.Default.Equals(elementType, arrayType.ElementType)
                ? type
                : new ArrayTypeSymbolImplementation(arrayType.BaseType, elementType, arrayType.ContainingSymbol, arrayType.ContainingType, arrayType.ContainingNamespace, [], arrayType.Rank, arrayType.FixedLength);
        }

        if (type is NamedTypeSymbol namedType)
        {
            var typeArguments = TypeSubstitution.GetShallowTypeArguments(namedType);
            if (typeArguments.IsDefaultOrEmpty)
                return type;

            TypeSymbol[]? substituted = null;
            for (int i = 0; i < typeArguments.Length; i++)
            {
                var original = typeArguments[i];
                var rewritten = SubstituteTypeParameters(original, map);
                if (substituted is null && !SymbolEqualityComparer.Default.Equals(rewritten, original))
                {
                    substituted = new TypeSymbol[typeArguments.Length];
                    for (int j = 0; j < i; j++)
                        substituted[j] = typeArguments[j];
                }

                if (substituted is not null)
                    substituted[i] = rewritten;
            }

            return substituted is null
                ? type
                : TypeSubstitution.GetDefinitionForSubstitution(namedType).Construct(substituted);
        }

        return type;
    }

    private NamedTypeSymbol? ResolveNamedTypeSyntax(Binder binder, TypeSyntax typeSyntax)
    {
        return binder.TryBindNamedTypeFromTypeSyntax(typeSyntax, out var namedType, reportDiagnostics: true)
            ? namedType
            : null;
    }

    public override Symbol? BindDeclaredSymbol(SyntaxNode node)
    {
        return node switch
        {
            MethodDeclarationSyntax method => BindMethodSymbol(method),
            ConstructorDeclarationSyntax ctor => BindConstructorSymbol(ctor),
            ParameterlessConstructorDeclarationSyntax initDecl => BindInitSymbol(initDecl),
            InitializerBlockDeclarationSyntax initBlockDecl => BindInitBlockSymbol(initBlockDecl),
            FinallyDeclarationSyntax finalDecl => BindFinallySymbol(finalDecl),
            OperatorDeclarationSyntax opDecl => BindOperatorSymbol(opDecl),
            ConversionOperatorDeclarationSyntax conversionDecl => BindConversionOperatorSymbol(conversionDecl),
            PropertyDeclarationSyntax property => BindPropertySymbol(property),
            EventDeclarationSyntax @event => BindEventSymbol(@event),
            IndexerDeclarationSyntax indexer => BindIndexerSymbol(indexer),
            AccessorDeclarationSyntax accessor => BindAccessorSymbol(accessor),
            VariableDeclaratorSyntax variable => BindFieldSymbol(variable),
            DelegateDeclarationSyntax del => BindDelegateSymbol(del),
            _ => base.BindDeclaredSymbol(node)
        };
    }

    private Symbol? BindFieldSymbol(VariableDeclaratorSyntax variable)
    {
        return _containingType.GetMembers()
            .OfType<FieldSymbol>()
            .FirstOrDefault(f => f.Name == variable.Identifier.ValueText &&
                                 f.DeclaringSyntaxReferences.Any(r => r.GetSyntax() == variable));
    }

    private Symbol? BindDelegateSymbol(DelegateDeclarationSyntax del)
    {
        return _containingType.GetMembers()
            .OfType<NamedTypeSymbol>()
            .Where(x => x.TypeKind == TypeKind.Delegate)
            .FirstOrDefault(f => f.Name == del.Identifier.ValueText &&
                                 f.DeclaringSyntaxReferences.Any(r => r.GetSyntax() == del));
    }

    private Symbol? BindMethodSymbol(MethodDeclarationSyntax method)
    {
        var identifierToken = ResolveExplicitInterfaceIdentifier(method.Identifier, method.ExplicitInterfaceSpecifier);
        var name = identifierToken.Kind == SyntaxKind.SelfKeyword ? "Invoke" : identifierToken.ValueText;

        return _containingType.GetMembers()
            .OfType<MethodSymbol>()
            .FirstOrDefault(m => m.Name == name &&
                                 m.DeclaringSyntaxReferences.Any(r => r.GetSyntax() == method));
    }

    private Symbol? BindOperatorSymbol(OperatorDeclarationSyntax operatorDecl)
    {
        if (!OperatorFacts.TryGetUserDefinedOperatorInfo(operatorDecl, out var operatorInfo))
            return null;

        var metadataName = operatorInfo.MetadataName;

        return _containingType.GetMembers()
            .OfType<MethodSymbol>()
            .FirstOrDefault(m => m.Name == metadataName &&
                                 m.MethodKind == MethodKind.UserDefinedOperator &&
                                 m.DeclaringSyntaxReferences.Any(r => r.GetSyntax() == operatorDecl));
    }

    private Symbol? BindConversionOperatorSymbol(ConversionOperatorDeclarationSyntax conversionDecl)
    {
        if (!OperatorFacts.TryGetConversionOperatorMetadataName(conversionDecl, out var metadataName))
            return null;

        return _containingType.GetMembers()
            .OfType<MethodSymbol>()
            .FirstOrDefault(m => m.Name == metadataName &&
                                 m.MethodKind == MethodKind.Conversion &&
                                 m.DeclaringSyntaxReferences.Any(r => r.GetSyntax() == conversionDecl));
    }

    private Symbol? BindConstructorSymbol(BaseConstructorDeclarationSyntax ctor)
    {
        var method = _containingType.GetMembers()
            .OfType<MethodSymbol>()
            .FirstOrDefault(m => m.Name == ".ctor" &&
                                 m.DeclaringSyntaxReferences.Any(r => r.GetSyntax() == ctor));

        return method;
    }

    private Symbol? BindInitSymbol(ParameterlessConstructorDeclarationSyntax initDecl)
    {
        var isStatic = initDecl.Modifiers.Any(m => m.Kind == SyntaxKind.StaticKeyword);
        var metadataName = isStatic ? ".cctor" : ".ctor";
        var methodKind = isStatic ? MethodKind.StaticConstructor : MethodKind.Constructor;

        return _containingType.GetMembers()
            .OfType<MethodSymbol>()
            .FirstOrDefault(m =>
                m.Name == metadataName &&
                m.MethodKind == methodKind &&
                m.DeclaringSyntaxReferences.Any(r => r.GetSyntax() == initDecl));
    }

    private Symbol? BindInitBlockSymbol(InitializerBlockDeclarationSyntax initBlockDecl)
    {
        var primaryConstructor = _containingType.GetMembers()
            .OfType<MethodSymbol>()
            .FirstOrDefault(static m =>
                m.MethodKind == MethodKind.Constructor &&
                m.DeclaringSyntaxReferences.Any(static r => r.GetSyntax() is TypeDeclarationSyntax { ParameterList: not null }));

        if (primaryConstructor is not null)
            return primaryConstructor;

        return _containingType.GetMembers()
            .OfType<MethodSymbol>()
            .FirstOrDefault(m =>
                m.MethodKind == MethodKind.Constructor &&
                m.DeclaringSyntaxReferences.Any(r => r.GetSyntax() == initBlockDecl));
    }

    private Symbol? BindFinallySymbol(FinallyDeclarationSyntax finalDecl)
    {
        return _containingType.GetMembers()
            .OfType<MethodSymbol>()
            .FirstOrDefault(m =>
                m.Name == "Finalize" &&
                m.MethodKind == MethodKind.Destructor &&
                m.DeclaringSyntaxReferences.Any(r => r.GetSyntax() == finalDecl));
    }

    private Symbol? BindPropertySymbol(PropertyDeclarationSyntax property)
    {
        var identifierToken = ResolveExplicitInterfaceIdentifier(property.Identifier, property.ExplicitInterfaceSpecifier);
        return _containingType.GetMembers()
            .OfType<PropertySymbol>()
            .FirstOrDefault(p => !p.IsIndexer &&
                                 p.Name == identifierToken.ValueText &&
                                 p.DeclaringSyntaxReferences.Any(r => r.GetSyntax() == property));
    }

    private Symbol? BindIndexerSymbol(IndexerDeclarationSyntax indexer)
    {
        return _containingType.GetMembers()
            .OfType<PropertySymbol>()
            .FirstOrDefault(p => p.IsIndexer &&
                                 p.DeclaringSyntaxReferences.Any(r => r.GetSyntax() == indexer));
    }

    private Symbol? BindAccessorSymbol(AccessorDeclarationSyntax accessor)
    {
        return _containingType.GetMembers()
            .OfType<PropertySymbol>()
            .SelectMany(p => new[] { p.GetMethod, p.SetMethod }.Where(m => m is not null))
            .Concat(_containingType.GetMembers()
                .OfType<EventSymbol>()
                .SelectMany(e => new[] { e.AddMethod, e.RemoveMethod }.Where(m => m is not null)))
            .FirstOrDefault(m => m!.DeclaringSyntaxReferences.Any(r => r.GetSyntax() == accessor));
    }

    private Symbol? BindEventSymbol(EventDeclarationSyntax @event)
    {
        var identifierToken = ResolveExplicitInterfaceIdentifier(@event.Identifier, @event.ExplicitInterfaceSpecifier);
        return _containingType.GetMembers()
            .OfType<EventSymbol>()
            .FirstOrDefault(e => e.Name == identifierToken.ValueText &&
                                 e.DeclaringSyntaxReferences.Any(r => r.GetSyntax() == @event));
    }

    private BlockBinder CreateMemberInitializerBinder(SyntaxNode initializer, bool isStatic)
    {
        var primary = !isStatic && _containingType is SourceNamedTypeSymbol source
            ? source.GetMembers(".ctor").OfType<SourceMethodSymbol>()
                .FirstOrDefault(static method => method.IsPrimaryConstructorSymbol)
            : null;
        var binder = primary is null
            ? new BlockBinder(_containingType, this)
            : new BlockBinder(primary, new MethodBinder(primary, this));
        SemanticModel?.CacheBinderForNode(initializer, binder);
        return binder;
    }

    public void BindFieldDeclaration(FieldDeclarationSyntax fieldDecl)
    {
        BindFieldLikeDeclaration(
            fieldDecl.Modifiers,
            fieldDecl.FieldKeyword,
            fieldDecl.Declaration,
            fieldDecl.GetReference());
    }

    public void BindConstDeclaration(ConstDeclarationSyntax constDecl)
    {
        BindFieldLikeDeclaration(
            constDecl.Modifiers,
            constDecl.ConstKeyword,
            constDecl.Declaration,
            constDecl.GetReference());
    }

    private void BindFieldLikeDeclaration(
        SyntaxTokenList modifiers,
        SyntaxToken declarationKeyword,
        VariableDeclarationSyntax declaration,
        SyntaxReference declarationReference)
    {
        var firstDeclaratorName = declaration.Declarators.Count > 0
            ? declaration.Declarators[0].Identifier.ValueText
            : "<field>";
        ReportPartialModifierNotSupported(modifiers, "field", firstDeclaratorName);
        if (IsNamespaceMembersContainer)
            ReportInvalidNamespaceMemberModifiers(
                modifiers,
                "const",
                firstDeclaratorName,
                allowExtern: declarationKeyword.IsKind(SyntaxKind.ConstKeyword));
        else
            ReportRedundantPublicModifierIfNeeded(modifiers);

        var fieldKeyword = declarationKeyword;
        var isConstDeclaration = declarationKeyword.IsKind(SyntaxKind.ConstKeyword);
        var isExternalConstant = isConstDeclaration && modifiers.Any(m => m.Kind == SyntaxKind.ExternKeyword);
        var isReadonlyField = modifiers.Any(m => m.Kind == SyntaxKind.ReadonlyKeyword);
        var isStatic = modifiers.Any(m => m.Kind == SyntaxKind.StaticKeyword) || isConstDeclaration;
        if (_containingType is SourceNamedTypeSymbol { IsReadOnly: true } and not SourceUnionSymbol &&
            !isStatic &&
            !isReadonlyField)
        {
            _diagnostics.ReportReadonlyStructMemberMustBeReadonly(
                firstDeclaratorName,
                declaration.GetLocation());
        }
        var hasNewModifier = modifiers.Any(m => m.Kind == SyntaxKind.NewKeyword);
        var isRequired = modifiers.Any(m => m.IsKind(SyntaxKind.RequiredKeyword));
        var fieldAccessibility = AccessibilityUtilities.DetermineAccessibility(
            modifiers,
            GetDefaultMemberAccessibility());

        foreach (var decl in declaration.Declarators)
        {
            ReportMemberNameMatchesContainingTypeIfNeeded(decl.Identifier.ValueText, decl.Identifier.GetLocation());

            TypeSymbol? fieldType = decl.TypeAnnotation is null
                ? null
                : ResolveTypeSyntaxForSignature(this, decl.TypeAnnotation.Type, RefKind.None);

            if (decl.TypeAnnotation is not null && fieldType is not null)
                fieldType = EnsureTypeValidForField(fieldType, decl.TypeAnnotation.Type.GetLocation());

            BoundExpression? initializer = null;
            object? constantValue = null;
            var constantValueComputed = false;

            if (isExternalConstant && decl.TypeAnnotation is null)
                _diagnostics.ReportExternalConstantRequiresType(decl.Identifier.ValueText, decl.Identifier.GetLocation());

            if (decl.Initializer is not null)
            {
                var exprBinder = CreateMemberInitializerBinder(decl.Initializer.Value, isStatic);
                initializer = fieldType is null
                    ? exprBinder.BindExpression(decl.Initializer.Value)
                    : exprBinder.BindExpressionWithTargetTypeForSemanticQuery(decl.Initializer.Value, fieldType);

                foreach (var diag in exprBinder.Diagnostics.AsEnumerable())
                    _diagnostics.Report(diag);

                if (decl.TypeAnnotation is null && initializer?.Type is { } inferred)
                    fieldType = TypeSymbolNormalization.NormalizeForInference(inferred);

                fieldType ??= Compilation.GetSpecialType(SpecialType.System_Object);

                if (!isConstDeclaration && initializer is not null)
                    initializer = ConvertMemberInitializer(initializer, fieldType, decl.Initializer.Value);

                if (isConstDeclaration && initializer is not BoundErrorExpression)
                {
                    if (!exprBinder.TryEvaluateConstant(initializer!, decl.Initializer.Value, out var evaluated))
                    {
                        _diagnostics.ReportConstFieldMustBeConstant(decl.Identifier.ValueText, decl.Initializer.Value.GetLocation());
                    }
                    else if (!ConstantValueEvaluator.TryConvert(fieldType, evaluated, out constantValue))
                    {
                        var display = fieldType.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat);
                        _diagnostics.ReportConstFieldCannotConvert(decl.Identifier.ValueText, display, decl.Initializer.Value.GetLocation());
                    }
                    else
                    {
                        constantValueComputed = true;
                        initializer = null;
                    }
                }
            }
            else
            {
                if (isConstDeclaration && !isExternalConstant)
                    _diagnostics.ReportConstFieldRequiresInitializer(decl.Identifier.ValueText, decl.Identifier.GetLocation());
            }

            fieldType ??= Compilation.GetSpecialType(SpecialType.System_Object);

            if (isExternalConstant)
            {
                if (Compilation.Options.ExternalConstantValues.TryGetValue(decl.Identifier.ValueText, out var externalValue))
                {
                    if (ConstantValueEvaluator.TryParseExternal(fieldType, externalValue, out var parsedValue))
                    {
                        constantValue = parsedValue;
                        constantValueComputed = true;
                        initializer = null;

                        if (decl.Initializer is not null)
                        {
                            _diagnostics.ReportExternalConstantInitializerOverridden(
                                decl.Identifier.ValueText,
                                decl.Identifier.GetLocation());
                        }
                    }
                    else
                    {
                        var display = fieldType.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat);
                        _diagnostics.ReportExternalConstantCannotConvert(
                            externalValue,
                            display,
                            decl.Identifier.ValueText,
                            decl.Identifier.GetLocation());
                    }
                }
                else if (decl.Initializer is null)
                {
                    _diagnostics.ReportExternalConstantRequiresValue(
                        decl.Identifier.ValueText,
                        decl.Identifier.GetLocation());
                }
            }

            if (fieldType is RefTypeSymbol refType)
            {
                if (!_containingType.IsRefLikeType)
                {
                    _diagnostics.ReportRefFieldRequiresRefStruct(
                        decl.Identifier.ValueText,
                        decl.Identifier.GetLocation());
                }

                if (isStatic)
                {
                    _diagnostics.ReportRefFieldCannotBeStatic(
                        decl.Identifier.ValueText,
                        decl.Identifier.GetLocation());
                }

                if (SemanticFacts.MayBeRefLike(refType.ElementType))
                {
                    _diagnostics.ReportRefFieldCannotReferToRefLikeType(
                        decl.Identifier.ValueText,
                        refType.ElementType.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat),
                        decl.Identifier.GetLocation());
                }
            }

            var isConst = isConstDeclaration && constantValueComputed;
            var initializerForSymbol = isConst ? null : initializer;
            var constantValueForSymbol = isConst ? constantValue : null;
            var isMutable = fieldKeyword.Kind switch
            {
                SyntaxKind.FieldKeyword => !isReadonlyField,
                SyntaxKind.ConstKeyword => false,
                _ => !isReadonlyField,
            };

            // Required fields must be mutable (assignable from an object initializer or equivalent init semantics).
            if (isRequired && !isMutable)
            {
                _diagnostics.ReportRequiredFieldMustBeMutable(decl.Identifier.ValueText, decl.Identifier.GetLocation());
            }

            var fieldTypeLocation = decl.TypeAnnotation?.Type.GetLocation() ?? decl.Identifier.GetLocation();
            ValidateTypeAccessibility(
                fieldType,
                fieldAccessibility,
                "field",
                GetMemberDisplayName(decl.Identifier.ValueText),
                $"field '{decl.Identifier.ValueText}'",
                fieldTypeLocation);

            ReportInstanceMemberInStaticTypeIfNeeded(
                isStatic,
                decl.Identifier.ValueText,
                decl.Identifier.GetLocation());

            if (!IsExtensionContainer)
            {
                var hiddenMember = FindHidingFieldCandidate(decl.Identifier.ValueText, isStatic, fieldType);
                ReportMemberHidingIfNeeded(hiddenMember, decl.Identifier.ValueText, hasNewModifier, decl.Identifier.GetLocation());
            }

            // Full binding may revisit a field after later member signatures become
            // available. Keep its canonical symbol and complete its initializer;
            // constructing a duplicate would leave earlier bound references stale.
            SourceFieldSymbol? existingField = null;
            foreach (var member in _containingType.GetMembers(decl.Identifier.ValueText))
            {
                if (member is SourceFieldSymbol field &&
                    SymbolDeclarationUtilities.HasDeclaringSpan(field, decl) &&
                    (isConstDeclaration || SymbolEqualityComparer.Default.Equals(field.Type, fieldType)))
                {
                    existingField = field;
                    break;
                }
            }
            if (existingField is not null)
            {
                if (isConstDeclaration)
                {
                    // A forward constant reference may have been unresolved during signature binding.
                    // Complete the canonical field instead of leaving earlier references on a stale symbol.
                    if (constantValueComputed)
                        existingField.CompleteConstant(fieldType, constantValue);
                }
                else
                {
                    existingField.SetInitializer(initializerForSymbol);
                }
                return;
            }

            var f = new SourceFieldSymbol(
                decl.Identifier.ValueText,
                fieldType,
                isStatic: isStatic,
                isMutable: isMutable,
                isConst: isConst,
                constantValue: constantValueForSymbol,
                _containingType,
                _containingType,
                CurrentNamespace!.AsSourceNamespace(),
                [decl.GetLocation()],
                [decl.GetReference(), declarationReference],
                initializerForSymbol,
                declaredAccessibility: fieldAccessibility
            );

            if (IsNamespaceMembersContainer && HasFileScopeModifier(modifiers))
                f.MarkFileScoped(decl.SyntaxTree?.FilePath);

            if (isRequired)
                f.MarkAsRequired();

            return;
        }
    }

    private BoundExpression ConvertMemberInitializer(BoundExpression initializer, TypeSymbol targetType, ExpressionSyntax syntax)
    {
        if (initializer is BoundErrorExpression || targetType.TypeKind == TypeKind.Error ||
            initializer.Type is not { } sourceType || sourceType.ContainsErrorType())
            return initializer;

        var conversion = Compilation.ClassifyConversion(sourceType, targetType);
        if (!conversion.Exists || !conversion.IsImplicit)
        {
            ReportCannotAssignFromTypeToType(sourceType, targetType, syntax.GetLocation());
            return new BoundErrorExpression(targetType, null, BoundExpressionReason.TypeMismatch);
        }

        return conversion.IsIdentity ? initializer : BoundFactory.CreateConversionExpression(initializer, targetType, conversion);
    }

    public MethodBinder BindMethodDeclaration(MethodDeclarationSyntax methodDecl)
    {
        var explicitInterfaceSpecifier = methodDecl.ExplicitInterfaceSpecifier;
        var identifierToken = ResolveExplicitInterfaceIdentifier(methodDecl.Identifier, explicitInterfaceSpecifier);
        var name = identifierToken.Kind == SyntaxKind.SelfKeyword ? "Invoke" : identifierToken.ValueText;
        ReportMemberNameMatchesContainingTypeIfNeeded(name, identifierToken.GetLocation());
        if (methodDecl.FuncKeyword.IsMissing)
            _diagnostics.ReportMethodDeclarationMissingFuncKeyword(name, methodDecl.Identifier.GetLocation());
        NamedTypeSymbol? explicitInterfaceType = null;
        MethodSymbol? explicitInterfaceMember = null;

        var metadataName = name;
        var displayName = name;
        var isExtensionContainer = IsExtensionContainer;

        if (explicitInterfaceSpecifier is not null)
        {
            var resolved = ResolveNamedTypeSyntax(this, explicitInterfaceSpecifier.Name);
            if (resolved is NamedTypeSymbol interfaceType && interfaceType.TypeKind == TypeKind.Interface)
            {
                explicitInterfaceType = interfaceType;
                var interfaceMetadataName = GetInterfaceMetadataName(interfaceType);
                metadataName = $"{interfaceMetadataName}.{name}";
                displayName = $"{interfaceType.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat)}.{name}";

                if (!ImplementsInterface(interfaceType))
                {
                    _diagnostics.ReportContainingTypeDoesNotImplementInterface(
                        _containingType.Name,
                        interfaceType.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat),
                        explicitInterfaceSpecifier.Name.GetLocation());
                }
            }
            else
            {
                _diagnostics.ReportExplicitInterfaceSpecifierMustBeInterface(explicitInterfaceSpecifier.Name.GetLocation());
            }
        }

        var paramInfos = new List<(string name, TypeSyntax? typeSyntax, RefKind refKind, ParameterSyntax syntax, bool isMutable)>();
        foreach (var p in methodDecl.ParameterList.Parameters)
        {
            ParameterSyntaxUtilities.ValidatePatternContext(p, methodDecl.Body is not null || methodDecl.ExpressionBody is not null, _diagnostics);
            var typeSyntax = ParameterSyntaxUtilities.GetDeclaredTypeSyntax(p);
            ReportParameterModifierByRefTypeConflictIfNeeded(p);
            var refKind = ParameterSyntaxUtilities.GetRefKind(p);

            if (p.BindingKeyword.Kind is SyntaxKind.LetKeyword or SyntaxKind.ValKeyword or SyntaxKind.VarKeyword)
            {
                _diagnostics.ReportParameterBindingKeywordNotAllowed(
                    p.BindingKeyword.Text,
                    p.Identifier.ValueText,
                    p.BindingKeyword.GetLocation());
            }

            var isMutable = refKind is RefKind.Ref or RefKind.Out;
            paramInfos.Add((ParameterSyntaxUtilities.GetParameterName(p, paramInfos.Count), typeSyntax, refKind, p, isMutable));
        }

        var modifiers = methodDecl.Modifiers;
        ReportOpenMemberModifier(modifiers, "method", name);
        ReportRedundantPublicModifierIfNeeded(modifiers);
        var hasStaticModifier = modifiers.Any(m => m.Kind == SyntaxKind.StaticKeyword);
        var isStatic = hasStaticModifier;
        var isAsync = modifiers.Any(m => m.Kind == SyntaxKind.AsyncKeyword);
        var isVirtual = modifiers.Any(m => m.Kind == SyntaxKind.VirtualKeyword);
        var hasOverrideModifier = modifiers.Any(m => m.Kind == SyntaxKind.OverrideKeyword);
        var isOverride = hasOverrideModifier;
        var isSealed = modifiers.Any(m => m.Kind is SyntaxKind.SealedKeyword or SyntaxKind.FinalKeyword);
        var isAbstract = modifiers.Any(m => m.Kind == SyntaxKind.AbstractKeyword)
            || _containingType.TypeKind == TypeKind.Interface && methodDecl.Body is null && methodDecl.ExpressionBody is null;
        var isExtern = modifiers.Any(m => m.Kind == SyntaxKind.ExternKeyword);
        var isPartial = modifiers.Any(m => m.Kind == SyntaxKind.PartialKeyword);
        var hasNewModifier = modifiers.Any(m => m.Kind == SyntaxKind.NewKeyword);
        var defaultAccessibility = GetDefaultMemberAccessibility();
        var methodAccessibility = AccessibilityUtilities.DetermineAccessibility(modifiers, defaultAccessibility);

        if (isPartial && _containingType is not SourceNamedTypeSymbol { HasPartialModifier: true })
        {
            _diagnostics.ReportPartialMethodRequiresPartialType(
                name,
                identifierToken.GetLocation());
        }

        if (isExtensionContainer)
        {
            isStatic = true;
            isVirtual = false;
            isOverride = false;
            isSealed = false;
            isAbstract = false;
            methodAccessibility = modifiers.Any(m => m.Kind == SyntaxKind.InternalKeyword)
                ? Accessibility.Internal
                : Accessibility.Public;
        }

        if (explicitInterfaceType is not null)
        {
            isStatic = false;
            isVirtual = false;
            isOverride = false;
            isSealed = false;
            isAbstract = false;
            methodAccessibility = Accessibility.Private;
        }

        ReportInstanceMemberInStaticTypeIfNeeded(
            isStatic,
            displayName,
            identifierToken.GetLocation());

        ValidateInheritanceModifiers(
            ref isAbstract,
            ref isVirtual,
            ref isOverride,
            ref isSealed,
            isStatic,
            displayName,
            identifierToken.GetLocation());

        if (isSealed && !isOverride && _containingType.TypeKind != TypeKind.Interface)
        {
            _diagnostics.ReportSealedMemberMustOverride(name, identifierToken.GetLocation());
            isSealed = false;
        }

        if (isAbstract && (methodDecl.Body is not null || methodDecl.ExpressionBody is not null))
        {
            _diagnostics.ReportAbstractMemberCannotHaveBody(name, identifierToken.GetLocation());
        }

        if (isExtern && !isStatic)
        {
            _diagnostics.ReportExternMemberMustBeStatic(name, identifierToken.GetLocation());
            isStatic = true;
        }

        if (isExtern && (methodDecl.Body is not null || methodDecl.ExpressionBody is not null))
        {
            _diagnostics.ReportExternMemberCannotHaveBody(name, identifierToken.GetLocation());
        }

        ValidateAbstractMemberInNonAbstractType(
            isAbstract,
            GetMemberDisplayName(displayName),
            identifierToken.GetLocation());

        if (isStatic && (isVirtual || isOverride))
        {
            if (isVirtual)
                _diagnostics.ReportStaticMemberCannotBeVirtualOrOverride(name, "virtual", identifierToken.GetLocation());
            if (isOverride)
                _diagnostics.ReportStaticMemberCannotBeVirtualOrOverride(name, "override", identifierToken.GetLocation());

            isVirtual = false;
            isOverride = false;
            isSealed = false;
            isAbstract = false;
        }

        if (isVirtual && !isOverride && _containingType.IsClosed && _containingType.TypeKind != TypeKind.Interface)
        {
            _diagnostics.ReportVirtualMemberInClosedType(name, _containingType.Name, identifierToken.GetLocation());
            isVirtual = false;
        }

        if (isPartial)
        {
            if (isExtensionContainer)
                _diagnostics.ReportModifierNotValidOnMember("partial", "extension method", name, identifierToken.GetLocation());

            if (explicitInterfaceType is not null)
                _diagnostics.ReportModifierNotValidOnMember("partial", "explicit interface method", name, identifierToken.GetLocation());

            if (_containingType.TypeKind == TypeKind.Interface)
                _diagnostics.ReportModifierNotValidOnMember("partial", "interface method", name, identifierToken.GetLocation());

            if (isAbstract)
                _diagnostics.ReportModifierNotValidOnMember("partial", "abstract method", name, identifierToken.GetLocation());

            if (isVirtual || isOverride || isSealed || isExtern || isAsync)
                _diagnostics.ReportModifierNotValidOnMember("partial", "method", name, identifierToken.GetLocation());
        }

        if (explicitInterfaceType is null)
            ValidateInterfaceMemberAccessibility(methodAccessibility,
                methodDecl.Body is not null || methodDecl.ExpressionBody is not null,
                isStatic, isAbstract, ref isVirtual, isSealed, name, identifierToken.GetLocation());

        MethodSymbol? overriddenMethod = null;

        var methodKind = explicitInterfaceType is not null ? MethodKind.ExplicitInterfaceImplementation : MethodKind.Ordinary;

        var defaultReturnType = isAsync
            ? Compilation.GetSpecialType(SpecialType.System_Threading_Tasks_Task)
            : Compilation.GetSpecialType(SpecialType.System_Unit);

        var methodSymbol = SemanticModel.GetOrCreateMethodSymbolForBinding(
            methodDecl,
            () => TryFindReusableMethodSignatureSkeleton(metadataName, methodDecl, paramInfos.Count, isExtensionContainer && !hasStaticModifier, out var skeleton)
                ? skeleton
                : new SourceMethodSymbol(
                    metadataName,
                    defaultReturnType,
                    ImmutableArray<SourceParameterSymbol>.Empty,
                    _containingType,
                    _containingType,
                    CurrentNamespace!.AsSourceNamespace(),
                    [methodDecl.GetLocation()],
                    [methodDecl.GetReference()],
                    isStatic: isStatic,
                    methodKind: methodKind,
                    isAsync: isAsync,
                    isVirtual: isVirtual,
                    isOverride: isOverride,
                    isSealed: isSealed,
                    isAbstract: isAbstract,
                    isExtern: isExtern,
                    declaredAccessibility: methodAccessibility));
        var hadPriorPartialSignature = methodSymbol.IsPartialMember;
        var priorPartialScopedKinds = hadPriorPartialSignature
            ? methodSymbol.Parameters.Select(static parameter => parameter.ScopedKind).ToImmutableArray()
            : ImmutableArray<ScopedKind>.Empty;
        var isExtensionMember = isExtensionContainer && !hasStaticModifier;

        if (isExtensionMember)
            methodSymbol.MarkDeclaredInExtension();

        // Bind method-declared type parameters first (e.g. <B>)
        InitializeMethodTypeParameters(methodSymbol, methodDecl.TypeParameterList, methodDecl.ConstraintClauses, methodDecl.SyntaxTree);

        // If we are inside an extension container, the lowering pipeline should already have
        // projected the extension container type parameters onto the method as method-owned
        // type parameters. We still need a substitution map so we can bind the receiver type
        // syntax (e.g. IEnumerable<T>) against the *method's* type parameter identity.
        IReadOnlyDictionary<string, TypeSymbol>? extensionTypeParameterSubstitutions = null;

        if (IsExtensionContainer && !_containingType.TypeParameters.IsDefaultOrEmpty)
        {
            var methodTypeParameters = methodSymbol.TypeParameters;

            // Expected invariant: lowered extension type params are the first method type params.
            // Do not infer this from arity alone: a generic extension method like
            // extension E<T> { func M<TResult>(...) } starts with TResult until the
            // receiver type parameters are projected onto the method symbol.
            if (StartsWithLoweredExtensionTypeParameters(methodTypeParameters))
            {
                var map = new Dictionary<string, TypeSymbol>(StringComparer.Ordinal);
                for (int i = 0; i < _containingType.TypeParameters.Length; i++)
                    map[_containingType.TypeParameters[i].Name] = methodTypeParameters[i];

                extensionTypeParameterSubstitutions = map;
            }
            else
            {
                // Fallback: only if method doesn't already have the lowered extension TPs
                var loweredExtensionTypeParameters = CreateExtensionTypeParameters(methodSymbol);
                if (!loweredExtensionTypeParameters.IsDefaultOrEmpty)
                {
                    var existing = methodSymbol.TypeParameters;
                    var merged = ImmutableArray.CreateBuilder<TypeParameterSymbol>(
                        loweredExtensionTypeParameters.Length + existing.Length);

                    merged.AddRange(loweredExtensionTypeParameters);
                    merged.AddRange(existing);

                    methodSymbol.SetTypeParameters(merged.ToImmutable());

                    var map = new Dictionary<string, TypeSymbol>(StringComparer.Ordinal);
                    var count = Math.Min(_containingType.TypeParameters.Length, loweredExtensionTypeParameters.Length);
                    for (int i = 0; i < count; i++)
                        map[_containingType.TypeParameters[i].Name] = loweredExtensionTypeParameters[i];

                    extensionTypeParameterSubstitutions = map;
                }
            }
        }

        var hasInvalidAsyncReturnType = false;

        var methodBinder = new MethodBinder(methodSymbol, this);
        methodBinder.EnsureTypeParameterConstraintTypesResolved(methodSymbol.TypeParameters);

        var declaredMethodTypeParameterCount = methodDecl.TypeParameterList?.Parameters.Count ?? 0;
        ValidateTypeParameterConstraintAccessibility(
            methodSymbol.TypeParameters.Skip(methodSymbol.TypeParameters.Length - declaredMethodTypeParameterCount),
            methodAccessibility,
            _containingType,
            GetMethodKindDisplay(methodKind),
            GetMemberDisplayName(displayName),
            _diagnostics);

        var signatureTypeResolutionOptions = CreateMemberSignatureTypeResolutionOptions(
            methodSymbol.TypeParameters,
            extensionTypeParameterSubstitutions);

        var returnType = methodDecl.ReturnType is null
            ? defaultReturnType
            : ResolveTypeSyntaxForSignature(methodBinder, methodDecl.ReturnType.Type, RefKind.None, signatureTypeResolutionOptions);

        TypeSymbol? functionOperand = null;
        if (methodDecl.FunctionType is { } functionAnnotation)
        {
            functionOperand = ResolveTypeSyntaxForSignature(methodBinder, functionAnnotation.Type, RefKind.None, signatureTypeResolutionOptions);
            if (!Compilation.SupportsFunctionTypeMethods ||
                functionOperand is not TypeParameterSymbol { ConstraintKind: TypeParameterConstraintKind.FunctionType } ||
                isAsync || isVirtual || isOverride || isExtern || isExtensionMember || methodSymbol.TypeParameters.Length != 0)
            {
                _diagnostics.ReportInvalidFunctionMethod("requires a nonvirtual neoCLR method and a declaring-type parameter constrained as func", functionAnnotation.GetLocation());
                functionOperand = null;
            }
            else
            {
                methodSymbol.SetDeclaredFunctionType(functionOperand);
                returnType = new FunctionReturnTypeSymbolImplementation(functionOperand, Compilation.GetSpecialType(SpecialType.System_Unit));
                if (methodDecl.ArgumentsBinding is null && !isAbstract)
                    _diagnostics.ReportInvalidFunctionMethod("an implementation requires a with arguments binding", functionAnnotation.GetLocation());
            }
        }

        if (isAsync && methodDecl.ReturnType is { } annotatedReturn && !IsValidAsyncReturnType(returnType))
        {
            var display = returnType.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat);
            var suggestedReturnType = AsyncReturnTypeUtilities.GetSuggestedAsyncReturnTypeDisplay(Compilation, returnType);
            _diagnostics.ReportAsyncReturnTypeMustBeTaskLike(display, suggestedReturnType, annotatedReturn.Type.GetLocation());
            returnType = Compilation.GetSpecialType(SpecialType.System_Threading_Tasks_Task);
            hasInvalidAsyncReturnType = true;
        }

        var resolvedParamInfos = new List<(string name, TypeSymbol type, RefKind refKind, ParameterSyntax syntax, bool isMutable)>();
        foreach (var (paramName, typeSyntax, refKind, syntax, isMutable) in paramInfos)
        {
            var resolvedType = typeSyntax is null
                ? Compilation.ErrorTypeSymbol
                : ResolveParameterTypeSyntaxForSignature(methodBinder, typeSyntax, refKind, signatureTypeResolutionOptions);
            resolvedType = NormalizeVarParamsParameterType(
                Compilation,
                syntax,
                resolvedType,
                paramName,
                _diagnostics,
                out _);
            resolvedParamInfos.Add((paramName, resolvedType, refKind, syntax, isMutable));
        }

        TypeSymbol? receiverType = null;
        if (isExtensionMember && _extensionReceiverTypeSyntax is not null)
        {
            receiverType = ResolveTypeSyntaxForSignature(
                methodBinder,
                _extensionReceiverTypeSyntax,
                RefKind.None,
                signatureTypeResolutionOptions);
        }

        var signatureParameters = resolvedParamInfos.Select(p => (p.type, p.refKind)).ToList();
        if (receiverType is not null)
            signatureParameters.Insert(0, (receiverType, RefKind.None));
        var signatureArray = signatureParameters.ToArray();

        var hasImplementationBody = methodDecl.Body is not null || methodDecl.ExpressionBody is not null;

        ValidateTypeAccessibility(
            returnType,
            methodAccessibility,
            GetMethodKindDisplay(methodKind),
            GetMemberDisplayName(displayName),
            "return",
            methodDecl.ReturnType?.Type.GetLocation() ?? methodDecl.Identifier.GetLocation());

        if (receiverType is not null && _extensionReceiverTypeSyntax is not null)
        {
            ValidateTypeAccessibility(
                receiverType,
                methodAccessibility,
                GetMethodKindDisplay(methodKind),
                GetMemberDisplayName(displayName),
                "receiver",
                _extensionReceiverTypeSyntax.GetLocation());
        }

        foreach (var (paramName, paramType, _, syntax, _) in resolvedParamInfos)
        {
            ValidateTypeAccessibility(
                paramType,
                methodAccessibility,
                GetMethodKindDisplay(methodKind),
                GetMemberDisplayName(displayName),
                $"parameter '{paramName}'",
                syntax.TypeAnnotation?.Type.GetLocation() ?? syntax.GetLocation());
        }

        if (explicitInterfaceType is not null)
        {
            explicitInterfaceMember = FindExplicitInterfaceImplementation(
                explicitInterfaceType,
                name,
                returnType,
                signatureArray);

            if (explicitInterfaceMember is null)
            {
                _diagnostics.ReportExplicitInterfaceMemberNotFound(
                    explicitInterfaceType.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat),
                    name,
                    identifierToken.GetLocation());
            }
        }

        if (explicitInterfaceType is null && isOverride)
        {
            var candidate = FindOverrideCandidate(name, returnType, signatureArray, methodSymbol.TypeParameters);

            var name2 = CreateSignature(name, returnType, signatureArray);

            if (candidate is null || !candidate.IsVirtual)
            {
                _diagnostics.ReportOverrideMemberNotFound(methodSymbol.ToDisplayString(), "method", identifierToken.GetLocation());
                isOverride = false;
                isVirtual = false;
                isSealed = false;
            }
            else if (candidate.IsFinal)
            {
                _diagnostics.ReportCannotOverrideSealedMember(name, candidate.Name, identifierToken.GetLocation());
                isOverride = false;
                isVirtual = false;
                isSealed = false;
            }
            else
            {
                overriddenMethod = candidate;
                isVirtual = true;
            }
        }

        methodSymbol.UpdateModifiers(isVirtual, isOverride, isSealed, isAbstract);

        if (explicitInterfaceType is null && !isOverride && !hasOverrideModifier && !isExtensionContainer)
        {
            var hiddenMember = FindHidingMethodCandidate(name, isStatic, signatureArray);
            ReportMemberHidingIfNeeded(hiddenMember, name, hasNewModifier, identifierToken.GetLocation());
        }

        if (overriddenMethod is not null)
            methodSymbol.SetOverriddenMethod(overriddenMethod);

        if (explicitInterfaceMember is not null)
            methodSymbol.SetExplicitInterfaceImplementations(ImmutableArray.Create(explicitInterfaceMember));

        var parameters = new List<SourceParameterSymbol>();
        var seenOptionalParameter = false;

        if (isExtensionMember && receiverType is not null && _extensionReceiverTypeSyntax is not null)
        {
            var receiverNamespace = CurrentNamespace!.AsSourceNamespace();
            var selfParameter = new SourceParameterSymbol(
                "self",
                receiverType,
                methodSymbol,
                _containingType,
                receiverNamespace,
                [_extensionReceiverTypeSyntax.GetLocation()],
                [_extensionReceiverTypeSyntax.GetReference()]);
            parameters.Add(selfParameter);
        }

        foreach (var (paramName, paramType, refKind, syntax, isMutable) in resolvedParamInfos)
        {
            var effectiveParamType = NormalizeVarParamsParameterType(
                Compilation,
                syntax,
                paramType,
                paramName,
                _diagnostics,
                out var isVarParams);
            var defaultResult = ProcessParameterDefault(
                syntax,
                effectiveParamType,
                paramName,
                _diagnostics,
                ref seenOptionalParameter, context: this);
            var pSymbol = new SourceParameterSymbol(
                paramName,
                effectiveParamType,
                methodSymbol,
                _containingType,
                CurrentNamespace!.AsSourceNamespace(),
                [syntax.Pattern?.GetLocation() ?? syntax.Identifier.GetLocation()],
                [syntax.GetReference()],
                refKind,
                defaultResult.HasExplicitDefaultValue,
                defaultResult.ExplicitDefaultValue,
                isMutable,
                isVarParams,
                ParameterSyntaxUtilities.GetScopedKind(syntax, effectiveParamType, _diagnostics),
                hasImplicitName: syntax.Pattern is not null
            );
            parameters.Add(pSymbol);
        }

        if (functionOperand is not null && methodDecl.ArgumentsBinding is { } argumentsBinding)
        {
            var nullableObject = new NullableTypeSymbol(Compilation.GetSpecialType(SpecialType.System_Object),
                null, null, null, []);
            parameters.Add(new SourceParameterSymbol(argumentsBinding.Identifier.ValueText,
                Compilation.CreateArrayTypeSymbol(nullableObject), methodSymbol, _containingType, CurrentNamespace,
                [argumentsBinding.Identifier.GetLocation()], [argumentsBinding.GetReference()]));
        }

        methodSymbol.SetReturnType(returnType);
        methodSymbol.SetParameters(parameters);
        if (overriddenMethod is not null)
            RefSafetyContractAnalyzer.ReportWeakenedParameterContracts(
                overriddenMethod,
                methodSymbol,
                methodDecl.ParameterList?.Parameters ?? default,
                _diagnostics);
        if (explicitInterfaceMember is not null)
            RefSafetyContractAnalyzer.ReportWeakenedParameterContracts(
                explicitInterfaceMember,
                methodSymbol,
                methodDecl.ParameterList?.Parameters ?? default,
                _diagnostics);
        methodSymbol.MarkSignatureBindingComplete();
        RemoveStaleMethodSignatureSkeletons(metadataName, methodSymbol);

        if (isPartial)
        {
            if (hadPriorPartialSignature)
            {
                RefSafetyContractAnalyzer.ReportMismatchedPartialParameters(
                    priorPartialScopedKinds,
                    methodSymbol,
                    methodDecl.ParameterList?.Parameters ?? default,
                    _diagnostics);
            }

            if (TryMergePartialMethodDeclaration(
                    metadataName,
                    name,
                    methodDecl,
                    methodSymbol,
                    methodBinder,
                    signatureArray,
                    hasImplementationBody,
                    out var mergedMethodBinder))
            {
                return mergedMethodBinder;
            }

            if (hasImplementationBody)
                methodSymbol.MarkAsPartialImplementation();
            else
                methodSymbol.MarkAsPartialDefinition();
        }

        CheckForDuplicateSignature(metadataName, displayName, signatureArray, identifierToken.GetLocation(), methodDecl, methodSymbol.TypeParameters.Length);

        if (hasInvalidAsyncReturnType)
            methodSymbol.MarkAsyncReturnTypeError();
        return methodBinder;
    }

    private void RemoveStaleMethodSignatureSkeletons(
        string metadataName,
        SourceMethodSymbol completedMethod)
    {
        if (_containingType is not SourceNamedTypeSymbol sourceType)
            return;

        foreach (var method in _containingType.GetMembers(metadataName).OfType<SourceMethodSymbol>().ToArray())
        {
            if (ReferenceEquals(method, completedMethod) ||
                !method.IsSignatureSkeleton ||
                method.IsPartialMember ||
                !MethodParameterSignaturesMatch(method, completedMethod))
            {
                continue;
            }

            sourceType.RemoveMember(method);
        }
    }

    private bool TryFindReusableMethodSignatureSkeleton(
        string metadataName,
        MethodDeclarationSyntax methodDecl,
        int declaredParameterCount,
        bool isExtensionMember,
        out SourceMethodSymbol skeleton)
    {
        var expectedParameterCount = declaredParameterCount + (isExtensionMember ? 1 : 0);
        var expectedArity = (methodDecl.TypeParameterList?.Parameters.Count ?? 0)
            + (IsExtensionContainer ? _containingType.TypeParameters.Length : 0);

        SourceMethodSymbol? parameterMatch = null;
        foreach (var method in _containingType.GetMembers(metadataName).OfType<SourceMethodSymbol>())
        {
            if (!method.IsSignatureSkeleton ||
                method.TypeParameters.Length != expectedArity ||
                method.Parameters.Length != expectedParameterCount)
            {
                continue;
            }

            foreach (var reference in method.DeclaringSyntaxReferences)
            {
                if (reference.GetSyntax() is not MethodDeclarationSyntax skeletonDeclaration)
                    continue;

                if (skeletonDeclaration.Identifier.ValueText == methodDecl.Identifier.ValueText &&
                    skeletonDeclaration.Identifier.Span == methodDecl.Identifier.Span)
                {
                    skeleton = method;
                    return true;
                }
            }

            if (ParameterSyntaxMatchesSkeleton(methodDecl, method, isExtensionMember))
            {
                if (parameterMatch is not null)
                {
                    parameterMatch = null;
                    break;
                }

                parameterMatch = method;
            }
        }

        if (parameterMatch is not null)
        {
            skeleton = parameterMatch;
            return true;
        }

        skeleton = null!;
        return false;
    }

    private bool ParameterSyntaxMatchesSkeleton(
        MethodDeclarationSyntax methodDecl,
        SourceMethodSymbol skeleton,
        bool isExtensionMember)
    {
        using var _ = _diagnostics.CreateNonReportingScope();
        var parameterOffset = isExtensionMember ? 1 : 0;
        if (skeleton.Parameters.Length != methodDecl.ParameterList.Parameters.Count + parameterOffset)
            return false;

        for (var i = 0; i < methodDecl.ParameterList.Parameters.Count; i++)
        {
            var parameterSyntax = methodDecl.ParameterList.Parameters[i];
            var skeletonParameter = skeleton.Parameters[i + parameterOffset];
            if (ParameterSyntaxUtilities.GetDeclaredTypeSyntax(parameterSyntax) is not { } typeSyntax)
                return false;

            var refKind = ParameterSyntaxUtilities.GetRefKind(parameterSyntax);
            var parameterType = ResolveParameterTypeSyntaxForSignature(
                this,
                typeSyntax,
                refKind);

            if (skeletonParameter.RefKind != refKind ||
                skeletonParameter.IsVarParams != IsVarParamsSyntax(parameterSyntax) ||
                !SignatureTypesMatch(skeletonParameter.Type, parameterType))
            {
                return false;
            }
        }

        return true;
    }

    private static bool MethodParameterSignaturesMatch(MethodSymbol left, MethodSymbol right)
    {
        if (left.Arity != right.Arity || left.Parameters.Length != right.Parameters.Length)
            return false;

        for (var i = 0; i < left.Parameters.Length; i++)
        {
            var leftParameter = left.Parameters[i];
            var rightParameter = right.Parameters[i];
            if (leftParameter.RefKind != rightParameter.RefKind ||
                leftParameter.IsVarParams != rightParameter.IsVarParams ||
                !SignatureTypesMatch(leftParameter.Type, rightParameter.Type))
            {
                return false;
            }
        }

        return true;
    }

    private static bool SignatureTypesMatch(TypeSymbol left, TypeSymbol right)
        => left.MetadataIdentityEquals(right) ||
           SymbolEqualityComparer.Default.Equals(left, right) ||
           string.Equals(left.ToDisplayString(), right.ToDisplayString(), StringComparison.Ordinal);

    private bool StartsWithLoweredExtensionTypeParameters(ImmutableArray<TypeParameterSymbol> methodTypeParameters)
    {
        if (methodTypeParameters.IsDefaultOrEmpty ||
            methodTypeParameters.Length < _containingType.TypeParameters.Length)
        {
            return false;
        }

        for (var i = 0; i < _containingType.TypeParameters.Length; i++)
        {
            if (!string.Equals(methodTypeParameters[i].Name, _containingType.TypeParameters[i].Name, StringComparison.Ordinal))
                return false;
        }

        return true;
    }

    private string CreateSignature(
        string name,
        TypeSymbol returnType,
        (TypeSymbol type, RefKind refKind)[] signatureArray)
    {
        static string RefPrefix(RefKind refKind) => refKind switch
        {
            RefKind.None => string.Empty,
            RefKind.Ref => "ref ",
            RefKind.Out => "out ",
            RefKind.In => "in ",
            RefKind.RefReadOnly => "ref readonly ",
            RefKind.RefReadOnlyParameter => "ref readonly ",
            _ => string.Empty
        };

        var paramStrings = signatureArray.Select(p =>
            RefPrefix(p.refKind) +
            p.type.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat));

        var paramsString = string.Join(", ", paramStrings);

        var returnString = returnType.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat);

        return $"{name}({paramsString}) -> {returnString}";
    }

    public MethodBinder BindOperatorDeclaration(OperatorDeclarationSyntax operatorDecl)
    {
        var operatorText = OperatorFacts.GetDisplayText(operatorDecl.OperatorToken.Kind);
        ReportPartialModifierNotSupported(operatorDecl.Modifiers, "operator", operatorText);
        var defaultAccessibility = GetDefaultMemberAccessibility();
        var operatorAccessibility = AccessibilityUtilities.DetermineAccessibility(operatorDecl.Modifiers, defaultAccessibility);
        var hasStaticModifier = operatorDecl.Modifiers.Any(m => m.Kind == SyntaxKind.StaticKeyword);

        if (_containingType.TypeKind is not TypeKind.Class and not TypeKind.Struct and not TypeKind.Interface)
            _diagnostics.ReportOperatorDeclarationMustBeInClassOrStruct(operatorText, operatorDecl.FuncKeyword.GetLocation());

        var isCompound = OperatorFacts.GetCompoundAssignmentMetadataName(operatorDecl.OperatorToken.Kind) is not null ||
            (operatorDecl.ParameterList.Parameters.Count == 0 &&
             OperatorFacts.GetInstanceIncrementMetadataName(operatorDecl.OperatorToken.Kind) is not null);
        if (isCompound && hasStaticModifier)
            _diagnostics.ReportModifierNotValidOnMember("static", "compound operator", operatorText, operatorDecl.FuncKeyword.GetLocation());
        if (isCompound && IsExtensionContainer)
            _diagnostics.ReportOperatorNotSupportedInExtensions(operatorText, operatorDecl.FuncKeyword.GetLocation());
        if (isCompound && _containingType.TypeKind == TypeKind.Interface)
            _diagnostics.ReportOperatorDeclarationMustBeInClassOrStruct(operatorText, operatorDecl.FuncKeyword.GetLocation());
        if (isCompound && _containingType.IsStatic)
            _diagnostics.ReportStaticClassCannotContainInstanceMember(_containingType.Name, operatorText, operatorDecl.FuncKeyword.GetLocation());
        if (isCompound)
        {
            foreach (var modifier in operatorDecl.Modifiers.Where(m => m.Kind is SyntaxKind.OpenKeyword or SyntaxKind.OverrideKeyword or SyntaxKind.AbstractKeyword))
                _diagnostics.ReportModifierNotValidOnMember(modifier.Text, "compound operator", operatorText, modifier.GetLocation());
        }

        if (!isCompound && !hasStaticModifier)
            _diagnostics.ReportOperatorMustBeStatic(operatorText, operatorDecl.FuncKeyword.GetLocation());

        if (operatorAccessibility != Accessibility.Public)
        {
            _diagnostics.ReportOperatorMustBePublic(operatorText, operatorDecl.FuncKeyword.GetLocation());
            operatorAccessibility = Accessibility.Public;
        }

        var parameterCount = operatorDecl.ParameterList.Parameters.Count;

        if (!OperatorFacts.TryGetUserDefinedOperatorInfo(operatorDecl, out var operatorInfo))
        {
            var expectedParameters = OperatorFacts.GetExpectedParameterCountDescription(operatorDecl.OperatorToken.Kind);
            _diagnostics.ReportOperatorParameterCountInvalid(operatorText, expectedParameters, operatorDecl.ParameterList.GetLocation());

            operatorInfo = new UserDefinedOperatorInfo(
                operatorText,
                parameterCount == 1 ? OperatorArity.Unary : OperatorArity.Binary);
        }

        if (operatorDecl.OperatorToken.Kind is SyntaxKind.AmpersandAmpersandToken or SyntaxKind.BarBarToken or SyntaxKind.AndToken or SyntaxKind.OrToken)
            _diagnostics.ReportLogicalOperatorRequiresTruthOperators(operatorText, operatorDecl.OperatorToken.GetLocation());

        var displayName = $"operator {operatorText}";
        var defaultReturnType = Compilation.GetSpecialType(SpecialType.System_Unit);

        var operatorSymbol = _containingType.GetMembers(operatorInfo.MetadataName)
            .OfType<SourceMethodSymbol>()
            .FirstOrDefault(method => method.MethodKind == MethodKind.UserDefinedOperator &&
                IsSameEffectiveDeclaration(method, operatorDecl)) ?? new SourceMethodSymbol(
            operatorInfo.MetadataName,
            defaultReturnType,
            ImmutableArray<SourceParameterSymbol>.Empty,
            _containingType,
            _containingType,
            CurrentNamespace!.AsSourceNamespace(),
            [operatorDecl.GetLocation()],
            [operatorDecl.GetReference()],
            isStatic: !isCompound,
            methodKind: MethodKind.UserDefinedOperator,
            isAbstract: _containingType.TypeKind == TypeKind.Interface && operatorDecl.Body is null && operatorDecl.ExpressionBody is null,
            declaredAccessibility: operatorAccessibility);

        InitializeMethodTypeParameters(
            operatorSymbol,
            typeParameterList: null,
            constraintClauses: SyntaxList<TypeParameterConstraintClauseSyntax>.Empty,
            operatorDecl.SyntaxTree);

        var operatorBinder = new MethodBinder(operatorSymbol, this);

        var returnType = operatorDecl.ReturnType is null
            ? defaultReturnType
            : ResolveTypeSyntaxForSignature(operatorBinder, operatorDecl.ReturnType.Type, RefKind.None);

        if (isCompound && returnType.SpecialType is not SpecialType.System_Unit and not SpecialType.System_Void)
            _diagnostics.ReportCompoundOperatorMustReturnUnit(operatorText, operatorDecl.ReturnType!.GetLocation());

        var resolvedParamInfos = new List<(string name, TypeSymbol type, RefKind refKind, ParameterSyntax syntax, bool isMutable)>();
        foreach (var p in operatorDecl.ParameterList.Parameters)
        {
            var typeSyntax = p.TypeAnnotation!.Type;
            ReportParameterModifierByRefTypeConflictIfNeeded(p);
            var refKind = ParameterSyntaxUtilities.GetRefKind(p);

            if (isCompound && refKind != RefKind.None)
                _diagnostics.ReportCompoundOperatorParameterMustBeValue(operatorText, p.GetLocation());

            var pType = ResolveParameterTypeSyntaxForSignature(operatorBinder, typeSyntax, refKind);
            pType = NormalizeVarParamsParameterType(
                Compilation,
                p,
                pType,
                p.Identifier.ValueText,
                _diagnostics,
                out _);
            if (p.BindingKeyword.Kind is SyntaxKind.LetKeyword or SyntaxKind.ValKeyword or SyntaxKind.VarKeyword)
            {
                _diagnostics.ReportParameterBindingKeywordNotAllowed(
                    p.BindingKeyword.Text,
                    p.Identifier.ValueText,
                    p.BindingKeyword.GetLocation());
            }

            var isMutable = refKind is RefKind.Ref or RefKind.Out;
            resolvedParamInfos.Add((p.Identifier.ValueText, pType, refKind, p, isMutable));
        }

        ValidateTypeAccessibility(
            returnType,
            operatorAccessibility,
            "operator",
            GetMemberDisplayName(displayName),
            "return",
            operatorDecl.ReturnType?.Type.GetLocation() ?? operatorDecl.OperatorToken.GetLocation());

        foreach (var (paramName, paramType, _, syntax, _) in resolvedParamInfos)
        {
            ValidateTypeAccessibility(
                paramType,
                operatorAccessibility,
                "operator",
                GetMemberDisplayName(displayName),
                $"parameter '{paramName}'",
                syntax.TypeAnnotation!.Type.GetLocation());
        }

        if (operatorDecl.OperatorToken.Kind is SyntaxKind.TrueKeyword or SyntaxKind.FalseKeyword)
        {
            if (returnType.SpecialType != SpecialType.System_Boolean || resolvedParamInfos.Count != 1 ||
                resolvedParamInfos[0].refKind != RefKind.None ||
                !SymbolEqualityComparer.Default.Equals(resolvedParamInfos[0].type.GetNonNullableType(), _containingType))
                _diagnostics.ReportTruthOperatorInvalidSignature(operatorText, operatorDecl.GetLocation());

            var partner = operatorDecl.OperatorToken.Kind == SyntaxKind.TrueKeyword ? SyntaxKind.FalseKeyword : SyntaxKind.TrueKeyword;
            var paired = _containingType.DeclaringSyntaxReferences
                .SelectMany(reference => reference.GetSyntax().ChildNodes().OfType<OperatorDeclarationSyntax>())
                .Any(declaration => declaration.OperatorToken.Kind == partner &&
                    declaration.ParameterList.Parameters.Count == 1 && resolvedParamInfos.Count == 1 &&
                    declaration.ParameterList.Parameters[0].TypeAnnotation is { } annotation &&
                    SymbolEqualityComparer.Default.Equals(
                        ResolveTypeSyntaxForSignature(operatorBinder, annotation.Type, RefKind.None), resolvedParamInfos[0].type));
            if (!paired)
                _diagnostics.ReportTruthOperatorPairRequired(operatorText, OperatorFacts.GetDisplayText(partner), operatorDecl.GetLocation());
        }

        if (operatorDecl.CheckedKeyword.Kind == SyntaxKind.CheckedKeyword)
        {
            OperatorFacts.TryGetUserDefinedOperatorInfo(operatorDecl.OperatorToken.Kind, parameterCount, out var ordinaryInfo);
            ValidateCheckedOperatorPair(operatorDecl, ordinaryInfo.MetadataName, operatorText, returnType,
                resolvedParamInfos.Select(p => (p.type, p.refKind)).ToArray(), operatorBinder, isStatic: !isCompound);
        }

        var signatureArray = resolvedParamInfos.Select(p => (p.type, p.refKind)).ToArray();
        CheckForDuplicateSignature(operatorInfo.MetadataName, displayName, signatureArray, operatorDecl.OperatorToken.GetLocation(), operatorDecl);

        var parameters = new List<SourceParameterSymbol>();
        var seenOptionalParameter = false;
        foreach (var (paramName, paramType, refKind, syntax, isMutable) in resolvedParamInfos)
        {
            var effectiveParamType = NormalizeVarParamsParameterType(
                Compilation,
                syntax,
                paramType,
                paramName,
                _diagnostics,
                out var isVarParams);
            var defaultResult = ProcessParameterDefault(
                syntax,
                effectiveParamType,
                paramName,
                _diagnostics,
                ref seenOptionalParameter, context: this);
            var pSymbol = new SourceParameterSymbol(
                paramName,
                effectiveParamType,
                operatorSymbol,
                _containingType,
                CurrentNamespace!.AsSourceNamespace(),
                [syntax.Identifier.GetLocation()],
                [syntax.GetReference()],
                refKind,
                defaultResult.HasExplicitDefaultValue,
                defaultResult.ExplicitDefaultValue,
                isMutable,
                isVarParams,
                ParameterSyntaxUtilities.GetScopedKind(syntax, effectiveParamType, _diagnostics)
            );
            parameters.Add(pSymbol);
        }

        operatorSymbol.SetReturnType(returnType);
        operatorSymbol.SetParameters(parameters);

        return operatorBinder;
    }

    public MethodBinder BindConversionOperatorDeclaration(ConversionOperatorDeclarationSyntax conversionDecl)
    {
        var operatorText = OperatorFacts.GetConversionOperatorDisplayText(conversionDecl.ConversionKindKeyword.Kind);
        ReportPartialModifierNotSupported(conversionDecl.Modifiers, "operator", operatorText);
        var defaultAccessibility = GetDefaultMemberAccessibility();
        var operatorAccessibility = AccessibilityUtilities.DetermineAccessibility(conversionDecl.Modifiers, defaultAccessibility);
        var hasStaticModifier = conversionDecl.Modifiers.Any(m => m.Kind == SyntaxKind.StaticKeyword);

        if (_containingType.TypeKind is not TypeKind.Class and not TypeKind.Struct)
            _diagnostics.ReportOperatorDeclarationMustBeInClassOrStruct(operatorText, conversionDecl.ConversionKindKeyword.GetLocation());

        if (!hasStaticModifier)
            _diagnostics.ReportOperatorMustBeStatic(operatorText, conversionDecl.ConversionKindKeyword.GetLocation());

        if (operatorAccessibility != Accessibility.Public)
        {
            _diagnostics.ReportOperatorMustBePublic(operatorText, conversionDecl.ConversionKindKeyword.GetLocation());
            operatorAccessibility = Accessibility.Public;
        }

        var parameterCount = conversionDecl.ParameterList.Parameters.Count;

        if (parameterCount != 1)
            _diagnostics.ReportOperatorParameterCountInvalid(operatorText, "1", conversionDecl.ParameterList.GetLocation());

        var defaultReturnType = Compilation.GetSpecialType(SpecialType.System_Unit);
        var metadataName = OperatorFacts.TryGetConversionOperatorMetadataName(conversionDecl, out var resolvedName)
            ? resolvedName
            : operatorText;

        var conversionSymbol = _containingType.GetMembers(metadataName)
            .OfType<SourceMethodSymbol>()
            .FirstOrDefault(method => method.MethodKind == MethodKind.Conversion &&
                IsSameEffectiveDeclaration(method, conversionDecl)) ?? new SourceMethodSymbol(
            metadataName,
            defaultReturnType,
            ImmutableArray<SourceParameterSymbol>.Empty,
            _containingType,
            _containingType,
            CurrentNamespace!.AsSourceNamespace(),
            [conversionDecl.GetLocation()],
            [conversionDecl.GetReference()],
            isStatic: true,
            methodKind: MethodKind.Conversion,
            declaredAccessibility: operatorAccessibility);

        InitializeMethodTypeParameters(
            conversionSymbol,
            typeParameterList: null,
            constraintClauses: SyntaxList<TypeParameterConstraintClauseSyntax>.Empty,
            conversionDecl.SyntaxTree);

        var conversionBinder = new MethodBinder(conversionSymbol, this);

        var returnType = conversionDecl.ReturnType is null
            ? defaultReturnType
            : ResolveTypeSyntaxForSignature(conversionBinder, conversionDecl.ReturnType.Type, RefKind.None);

        var resolvedParamInfos = new List<(string name, TypeSymbol type, RefKind refKind, ParameterSyntax syntax, bool isMutable)>();
        foreach (var p in conversionDecl.ParameterList.Parameters)
        {
            var typeSyntax = p.TypeAnnotation!.Type;
            ReportParameterModifierByRefTypeConflictIfNeeded(p);
            var refKind = ParameterSyntaxUtilities.GetRefKind(p);

            var pType = ResolveParameterTypeSyntaxForSignature(conversionBinder, typeSyntax, refKind);
            pType = NormalizeVarParamsParameterType(
                Compilation,
                p,
                pType,
                p.Identifier.ValueText,
                _diagnostics,
                out _);
            if (p.BindingKeyword.Kind is SyntaxKind.LetKeyword or SyntaxKind.ValKeyword or SyntaxKind.VarKeyword)
            {
                _diagnostics.ReportParameterBindingKeywordNotAllowed(
                    p.BindingKeyword.Text,
                    p.Identifier.ValueText,
                    p.BindingKeyword.GetLocation());
            }

            var isMutable = refKind is RefKind.Ref or RefKind.Out;
            resolvedParamInfos.Add((p.Identifier.ValueText, pType, refKind, p, isMutable));
        }

        ValidateTypeAccessibility(
            returnType,
            operatorAccessibility,
            "operator",
            GetMemberDisplayName(operatorText),
            "return",
            conversionDecl.ReturnType?.Type.GetLocation() ?? conversionDecl.ConversionKindKeyword.GetLocation());

        foreach (var (paramName, paramType, _, syntax, _) in resolvedParamInfos)
        {
            ValidateTypeAccessibility(
                paramType,
                operatorAccessibility,
                "operator",
                GetMemberDisplayName(operatorText),
                $"parameter '{paramName}'",
                syntax.TypeAnnotation?.Type.GetLocation() ?? syntax.GetLocation());
        }

        if (conversionDecl.CheckedKeyword.Kind == SyntaxKind.CheckedKeyword)
        {
            OperatorFacts.TryGetConversionOperatorMetadataName(conversionDecl.ConversionKindKeyword.Kind, out var ordinaryName);
            ValidateCheckedOperatorPair(conversionDecl, ordinaryName, operatorText, returnType,
                resolvedParamInfos.Select(p => (p.type, p.refKind)).ToArray(), conversionBinder, isStatic: true);
        }

        var signatureArray = resolvedParamInfos.Select(p => (p.type, p.refKind)).ToArray();
        CheckForDuplicateSignature(metadataName, operatorText, signatureArray, conversionDecl.ConversionKindKeyword.GetLocation(), conversionDecl, conversionReturnType: returnType);

        var parameters = new List<SourceParameterSymbol>();
        var seenOptionalParameter = false;
        foreach (var (paramName, paramType, refKind, syntax, isMutable) in resolvedParamInfos)
        {
            var effectiveParamType = NormalizeVarParamsParameterType(
                Compilation,
                syntax,
                paramType,
                paramName,
                _diagnostics,
                out var isVarParams);
            var defaultResult = ProcessParameterDefault(
                syntax,
                effectiveParamType,
                paramName,
                _diagnostics,
                ref seenOptionalParameter, context: this);
            var pSymbol = new SourceParameterSymbol(
                paramName,
                effectiveParamType,
                conversionSymbol,
                _containingType,
                CurrentNamespace!.AsSourceNamespace(),
                [syntax.Identifier.GetLocation()],
                [syntax.GetReference()],
                refKind,
                defaultResult.HasExplicitDefaultValue,
                defaultResult.ExplicitDefaultValue,
                isMutable,
                isVarParams,
                ParameterSyntaxUtilities.GetScopedKind(syntax, effectiveParamType, _diagnostics)
            );
            parameters.Add(pSymbol);
        }

        conversionSymbol.SetReturnType(returnType);
        conversionSymbol.SetParameters(parameters);

        return conversionBinder;
    }

    private void ValidateCheckedOperatorPair(
        BaseMethodDeclarationSyntax declaration,
        string ordinaryName,
        string operatorText,
        TypeSymbol returnType,
        (TypeSymbol type, RefKind refKind)[] parameters,
        MethodBinder binder,
        bool isStatic)
    {
        if (OperatorFacts.GetCheckedMetadataName(ordinaryName) is null)
        {
            _diagnostics.ReportCheckedOperatorNotSupported(operatorText, declaration.GetLocation());
            return;
        }

        // Resolve syntax signatures rather than binding sibling methods: declaration binding
        // may be lazy, and asking for sibling symbols here would introduce recursion.
        foreach (var candidate in _containingType.DeclaringSyntaxReferences
            .SelectMany(reference => reference.GetSyntax().ChildNodes()))
        {
            ParameterListSyntax candidateParameters;
            ArrowTypeClauseSyntax? candidateReturn;
            SyntaxTokenList candidateModifiers;
            switch (candidate)
            {
                case OperatorDeclarationSyntax op when declaration is OperatorDeclarationSyntax &&
                    op.CheckedKeyword.Kind != SyntaxKind.CheckedKeyword &&
                    OperatorFacts.TryGetUserDefinedOperatorInfo(op, out var info) && info.MetadataName == ordinaryName:
                    candidateParameters = op.ParameterList;
                    candidateReturn = op.ReturnType;
                    candidateModifiers = op.Modifiers;
                    break;
                case ConversionOperatorDeclarationSyntax conversion when declaration is ConversionOperatorDeclarationSyntax &&
                    conversion.CheckedKeyword.Kind != SyntaxKind.CheckedKeyword &&
                    OperatorFacts.TryGetConversionOperatorMetadataName(conversion, out var name) && name == ordinaryName:
                    candidateParameters = conversion.ParameterList;
                    candidateReturn = conversion.ReturnType;
                    candidateModifiers = conversion.Modifiers;
                    break;
                default:
                    continue;
            }

            if (candidateModifiers.Any(m => m.Kind == SyntaxKind.StaticKeyword) != isStatic ||
                candidateParameters.Parameters.Count != parameters.Length)
                continue;

            var candidateReturnType = candidateReturn is null
                ? Compilation.GetSpecialType(SpecialType.System_Unit)
                : ResolveTypeSyntaxForSignature(binder, candidateReturn.Type, RefKind.None);
            if (!SymbolEqualityComparer.Default.Equals(returnType, candidateReturnType))
                continue;

            var matches = true;
            for (var i = 0; i < parameters.Length; i++)
            {
                var parameter = candidateParameters.Parameters[i];
                if (parameter.TypeAnnotation is null || ParameterSyntaxUtilities.GetRefKind(parameter) != parameters[i].refKind ||
                    !SymbolEqualityComparer.Default.Equals(parameters[i].type,
                        ResolveParameterTypeSyntaxForSignature(binder, parameter.TypeAnnotation.Type, parameters[i].refKind)))
                {
                    matches = false;
                    break;
                }
            }
            if (matches)
                return;
        }

        _diagnostics.ReportCheckedOperatorPairRequired(operatorText, declaration.GetLocation());
    }

    private bool ImplementsInterface(NamedTypeSymbol interfaceType)
    {
        TryEnsureSourceInterfaceHierarchyAvailable(_containingType);
        TryEnsureSourceInterfaceHierarchyAvailable(interfaceType);

        if (_containingType.Interfaces.Contains(interfaceType, SymbolEqualityComparer.Default))
            return true;

        if (_containingType.AllInterfaces.Contains(interfaceType, SymbolEqualityComparer.Default))
            return true;

        foreach (var implementedInterface in _containingType.Interfaces)
        {
            if (InterfaceEqualsOrInheritsFrom(implementedInterface, interfaceType))
                return true;
        }

        return false;
    }

    private static bool InterfaceEqualsOrInheritsFrom(NamedTypeSymbol candidate, NamedTypeSymbol interfaceType)
    {
        var seen = new HashSet<Symbol>(SymbolEqualityComparer.Default);
        return InterfaceEqualsOrInheritsFrom(candidate, interfaceType, seen);

        static bool InterfaceEqualsOrInheritsFrom(
            NamedTypeSymbol candidate,
            NamedTypeSymbol interfaceType,
            HashSet<Symbol> seen)
        {
            if (!seen.Add(candidate))
                return false;

            if (SymbolEqualityComparer.Default.Equals(candidate, interfaceType))
                return true;

            TryEnsureSourceInterfaceHierarchyAvailable(candidate);

            foreach (var inherited in candidate.Interfaces)
            {
                if (InterfaceEqualsOrInheritsFrom(inherited, interfaceType, seen))
                    return true;
            }

            return false;
        }
    }

    private static void TryEnsureSourceInterfaceHierarchyAvailable(NamedTypeSymbol type)
    {
        var seen = new HashSet<Symbol>(SymbolEqualityComparer.Default);
        TryEnsureSourceInterfaceHierarchyAvailable(type, seen);

        static void TryEnsureSourceInterfaceHierarchyAvailable(NamedTypeSymbol type, HashSet<Symbol> seen)
        {
            if (!seen.Add(type))
                return;

            if (type is SourceNamedTypeSymbol or { OriginalDefinition: SourceNamedTypeSymbol })
                TryEnsureSourceInterfaceMembersAvailable(type, ExplicitInterfaceMemberLookupKind.PropertyOrEvent);

            foreach (var interfaceType in type.Interfaces)
                TryEnsureSourceInterfaceHierarchyAvailable(interfaceType, seen);
        }
    }

    private enum ExplicitInterfaceMemberLookupKind
    {
        Method,
        PropertyOrEvent
    }

    private ImmutableArray<Symbol> GetExplicitInterfaceMembers(
        NamedTypeSymbol interfaceType,
        string memberName,
        ExplicitInterfaceMemberLookupKind lookupKind)
    {
        var members = interfaceType.GetMembers(memberName);
        if (members.IsDefaultOrEmpty && TryEnsureSourceInterfaceMembersAvailable(interfaceType, lookupKind))
            members = interfaceType.GetMembers(memberName);

        return members.Where(member => AccessibilityUtilities.IsAccessible(member, _containingType) &&
            member is not MethodSymbol { IsFinal: true }).ToImmutableArray();
    }

    private static bool TryEnsureSourceInterfaceMembersAvailable(
        NamedTypeSymbol interfaceType,
        ExplicitInterfaceMemberLookupKind lookupKind)
    {
        var sourceInterface = interfaceType as SourceNamedTypeSymbol
            ?? interfaceType.OriginalDefinition as SourceNamedTypeSymbol;

        if (sourceInterface is null)
            return false;

        if (sourceInterface.ContainingAssembly is not SourceAssemblySymbol sourceAssembly)
            return false;

        var compilation = sourceAssembly.Compilation;
        var ensured = false;

        foreach (var syntaxReference in sourceInterface.DeclaringSyntaxReferences)
        {
            var syntaxTree = syntaxReference.SyntaxTree;
            if (syntaxTree is null)
                continue;

            var semanticModel = compilation.GetSemanticModel(syntaxTree);
            if (lookupKind == ExplicitInterfaceMemberLookupKind.PropertyOrEvent &&
                !semanticModel.RootBinderCreated)
            {
                semanticModel.EnsureRootBinderCreated();
            }

            ensured = true;
        }

        return ensured;
    }

    private MethodSymbol? FindExplicitInterfaceImplementation(
        NamedTypeSymbol interfaceType,
        string methodName,
        TypeSymbol returnType,
        (TypeSymbol type, RefKind refKind)[] parameters)
    {
        var shapeCandidates = ImmutableArray.CreateBuilder<MethodSymbol>();

        foreach (var member in GetExplicitInterfaceMembers(interfaceType, methodName, ExplicitInterfaceMemberLookupKind.Method).OfType<MethodSymbol>())
        {
            if (member.IsStatic)
                continue;

            if (!MethodShapeMatchesForExplicitImplementation(member, parameters))
                continue;

            shapeCandidates.Add(member);

            if (!ReturnTypesMatch(returnType, member.ReturnType))
            {
                if (IsPotentiallyUnboundSourceMethodSignature(member, parameters.Length))
                    continue;

                continue;
            }

            if (!ExplicitImplementationSignaturesMatch(member, parameters))
            {
                if (IsPotentiallyUnboundSourceMethodSignature(member, parameters.Length))
                    continue;

                continue;
            }

            return member;
        }

        return shapeCandidates.Count == 1
            ? shapeCandidates[0]
            : null;
    }

    private PropertySymbol? FindExplicitInterfacePropertyImplementation(
        NamedTypeSymbol interfaceType,
        string propertyName,
        TypeSymbol propertyType,
        bool isIndexer,
        (TypeSymbol type, RefKind refKind)[] parameters)
    {
        var shapeCandidates = ImmutableArray.CreateBuilder<PropertySymbol>();

        foreach (var property in GetExplicitInterfaceMembers(interfaceType, propertyName, ExplicitInterfaceMemberLookupKind.PropertyOrEvent).OfType<PropertySymbol>())
        {
            if (property.IsIndexer != isIndexer)
                continue;

            if (!PropertyShapeMatchesForExplicitImplementation(property, parameters))
                continue;

            shapeCandidates.Add(property);

            if (!TypesMatchForExplicitImplementation(property.Type, propertyType))
            {
                if (IsPotentiallyUnboundSourcePropertySignature(property, parameters.Length))
                    continue;

                continue;
            }

            if (isIndexer && !IndexerParametersMatch(property, parameters))
            {
                if (IsPotentiallyUnboundSourcePropertySignature(property, parameters.Length))
                    continue;

                continue;
            }

            return property;
        }

        return shapeCandidates.Count == 1
            ? shapeCandidates[0]
            : null;
    }

    private static bool MethodShapeMatchesForExplicitImplementation(
        MethodSymbol method,
        (TypeSymbol type, RefKind refKind)[] parameters)
    {
        if (method.Parameters.Length == parameters.Length)
            return true;

        return IsPotentiallyUnboundSourceMethodSignature(method, parameters.Length);
    }

    private static bool PropertyShapeMatchesForExplicitImplementation(
        PropertySymbol property,
        (TypeSymbol type, RefKind refKind)[] parameters)
    {
        if (!property.IsIndexer)
            return parameters.Length == 0;

        if (property.Parameters.Length == parameters.Length)
            return true;

        return IsPotentiallyUnboundSourcePropertySignature(property, parameters.Length);
    }

    private EventSymbol? FindExplicitInterfaceEventImplementation(
        NamedTypeSymbol interfaceType,
        string eventName,
        TypeSymbol eventType)
    {
        var shapeCandidates = ImmutableArray.CreateBuilder<EventSymbol>();

        foreach (var @event in GetExplicitInterfaceMembers(interfaceType, eventName, ExplicitInterfaceMemberLookupKind.PropertyOrEvent).OfType<EventSymbol>())
        {
            shapeCandidates.Add(@event);

            if (!TypesMatchForExplicitImplementation(@event.Type, eventType))
                continue;

            return @event;
        }

        if (shapeCandidates.Count == 1)
            return shapeCandidates[0];

        return null;
    }

    private static string GetInterfaceMetadataName(NamedTypeSymbol interfaceType)
    {
        // Explicit members of different constructions need distinct CLR member names.
        if (interfaceType.Arity > 0)
            return interfaceType.ToDisplayString(new SymbolDisplayFormat()
                .WithTypeQualificationStyle(SymbolDisplayTypeQualificationStyle.NameAndContainingTypesAndNamespaces)
                .WithGenericsOptions(SymbolDisplayGenericsOptions.IncludeTypeParameters));

        var metadataName = interfaceType.ToFullyQualifiedMetadataName();
        if (!string.IsNullOrEmpty(metadataName) && metadataName[0] == '.')
            return metadataName[1..];

        return metadataName;
    }

    private static bool ReturnTypesMatch(TypeSymbol candidateReturnType, TypeSymbol interfaceReturnType)
    {
        if (TypesMatchForExplicitImplementation(candidateReturnType, interfaceReturnType))
            return true;

        if (candidateReturnType.SpecialType == SpecialType.System_Unit && interfaceReturnType.SpecialType == SpecialType.System_Void)
            return true;

        if (candidateReturnType.SpecialType == SpecialType.System_Void && interfaceReturnType.SpecialType == SpecialType.System_Unit)
            return true;

        return false;
    }

    private static bool ExplicitImplementationSignaturesMatch(MethodSymbol existing, (TypeSymbol type, RefKind refKind)[] parameters)
    {
        if (existing.Parameters.Length != parameters.Length)
            return false;

        for (int i = 0; i < parameters.Length; i++)
        {
            var existingParam = existing.Parameters[i];
            var newParam = parameters[i];

            if (existingParam.RefKind != newParam.refKind)
                return false;

            if (!TypesMatchForExplicitImplementation(existingParam.Type, newParam.type))
                return false;
        }

        return true;
    }

    private static bool TypesMatchForExplicitImplementation(TypeSymbol existingType, TypeSymbol newType)
    {
        var existing = StripNullableReference(existingType);
        var candidate = StripNullableReference(newType);

        if (existing.TypeKind == TypeKind.Error || candidate.TypeKind == TypeKind.Error)
            return true;

        if (existing.MetadataIdentityEquals(candidate))
            return true;

        return SymbolEqualityComparer.Default.Equals(existing, candidate);
    }

    private static bool IsPotentiallyUnboundSourceMethodSignature(MethodSymbol method, int expectedParameterCount)
    {
        if (method is not SourceMethodSymbol)
            return false;

        var syntaxReference = method.DeclaringSyntaxReferences.FirstOrDefault();
        if (syntaxReference?.GetSyntax() is not MethodDeclarationSyntax syntax)
            return false;

        if (syntax.ParameterList.Parameters.Count != expectedParameterCount)
            return true;

        if (syntax.ReturnType is not null && method.ReturnType.SpecialType == SpecialType.System_Unit)
            return true;

        return false;
    }

    private static bool IsPotentiallyUnboundSourcePropertySignature(PropertySymbol property, int expectedParameterCount)
    {
        if (property is not SourcePropertySymbol)
            return false;

        var syntaxReference = property.DeclaringSyntaxReferences.FirstOrDefault();
        if (syntaxReference?.GetSyntax() is PropertyDeclarationSyntax propertySyntax)
        {
            return property.Type.TypeKind == TypeKind.Error;
        }

        if (syntaxReference?.GetSyntax() is IndexerDeclarationSyntax indexerSyntax)
        {
            if (indexerSyntax.ParameterList.Parameters.Count != expectedParameterCount)
                return true;

            return property.Type.TypeKind == TypeKind.Error;
        }

        return false;
    }

    public MethodBinder BindConstructorDeclaration(ConstructorDeclarationSyntax ctorDecl)
    {
        var existing = _containingType.GetMembers().OfType<SourceMethodSymbol>().FirstOrDefault(method =>
            method.MethodKind is MethodKind.Constructor or MethodKind.StaticConstructor &&
            method.DeclaringSyntaxReferences.Any(reference => reference.SyntaxTree == ctorDecl.SyntaxTree && reference.Span == ctorDecl.Span));
        ReportPartialModifierNotSupported(ctorDecl.Modifiers, "constructor", _containingType.Name);
        ReportRedundantPublicModifierIfNeeded(ctorDecl.Modifiers);
        var isStatic = ctorDecl.Modifiers.Any(m => m.Kind == SyntaxKind.StaticKeyword);
        var defaultAccessibility = GetDefaultMemberAccessibility();
        var ctorAccessibility = AccessibilityUtilities.DetermineAccessibility(ctorDecl.Modifiers, defaultAccessibility);
        if (isStatic)
            ctorAccessibility = Accessibility.Private;

        ReportInstanceMemberInStaticTypeIfNeeded(
            isStatic,
            "init",
            ctorDecl.GetLocation());

        var paramInfos = new List<(string name, TypeSymbol type, RefKind refKind, ParameterSyntax syntax, bool isMutable)>();
        foreach (var p in ctorDecl.ParameterList.Parameters)
        {
            var typeSyntax = p.TypeAnnotation?.Type;
            ReportParameterModifierByRefTypeConflictIfNeeded(p);
            var refKind = ParameterSyntaxUtilities.GetRefKind(p);

            var pType = typeSyntax is null
                ? Compilation.ErrorTypeSymbol
                : ResolveParameterTypeSyntaxForSignature(this, typeSyntax, refKind);
            pType = NormalizeVarParamsParameterType(
                Compilation,
                p,
                pType,
                p.Identifier.ValueText,
                _diagnostics,
                out _);
            if (typeSyntax is null)
            {
                _diagnostics.ReportParameterTypeAnnotationRequired(
                    p.Identifier.ValueText,
                    p.Identifier.GetLocation());
            }

            var bindingKeywordKind = p.BindingKeyword.Kind;
            if (refKind == RefKind.None && bindingKeywordKind is SyntaxKind.ValKeyword or SyntaxKind.VarKeyword)
            {
                var bindingKeywordText = p.BindingKeyword.Text;
                _diagnostics.ReportConstructorParameterPromotionRequiresPrimaryConstructor(
                    p.Identifier.ValueText,
                    bindingKeywordText,
                    p.BindingKeyword.GetLocation());
            }
            else if (bindingKeywordKind is SyntaxKind.LetKeyword or SyntaxKind.ValKeyword or SyntaxKind.VarKeyword)
            {
                _diagnostics.ReportParameterBindingKeywordNotAllowed(
                    p.BindingKeyword.Text,
                    p.Identifier.ValueText,
                    p.BindingKeyword.GetLocation());
            }

            var isMutable = refKind is RefKind.Ref or RefKind.Out;
            paramInfos.Add((p.Identifier.ValueText, pType, refKind, p, isMutable));
        }

        foreach (var (paramName, paramType, _, syntax, _) in paramInfos)
        {
            ValidateTypeAccessibility(
                paramType,
                ctorAccessibility,
                "constructor",
                GetMemberDisplayName(".ctor"),
                $"parameter '{paramName}'",
                syntax.TypeAnnotation?.Type.GetLocation() ?? syntax.Identifier.GetLocation());
        }

        var constructorMetadataName = isStatic ? ".cctor" : ".ctor";
        var constructorKind = isStatic ? MethodKind.StaticConstructor : MethodKind.Constructor;

        CheckForDuplicateSignature(constructorMetadataName, _containingType.Name, paramInfos.Select(p => (p.type, p.refKind)).ToArray(), ctorDecl.GetLocation(), ctorDecl);

        var ctorSymbol = existing ?? new SourceMethodSymbol(
            constructorMetadataName,
            Compilation.GetSpecialType(SpecialType.System_Unit),
            ImmutableArray<SourceParameterSymbol>.Empty,
            _containingType,
            _containingType,
            CurrentNamespace!.AsSourceNamespace(),
            [ctorDecl.GetLocation()],
            [ctorDecl.GetReference()],
            isStatic: isStatic,
            methodKind: constructorKind,
            declaredAccessibility: ctorAccessibility);

        var parameters = new List<SourceParameterSymbol>();
        var seenOptionalParameter = false;
        foreach (var (paramName, paramType, refKind, syntax, isMutable) in paramInfos)
        {
            var effectiveParamType = NormalizeVarParamsParameterType(
                Compilation,
                syntax,
                paramType,
                paramName,
                _diagnostics,
                out var isVarParams);
            var defaultResult = ProcessParameterDefault(
                syntax,
                effectiveParamType,
                paramName,
                _diagnostics,
                ref seenOptionalParameter, context: this);
            var pSymbol = new SourceParameterSymbol(
                paramName,
                effectiveParamType,
                ctorSymbol,
                _containingType,
                CurrentNamespace!.AsSourceNamespace(),
                [syntax.Identifier.GetLocation()],
                [syntax.GetReference()],
                refKind,
                defaultResult.HasExplicitDefaultValue,
                defaultResult.ExplicitDefaultValue,
                isMutable,
                isVarParams,
                ParameterSyntaxUtilities.GetScopedKind(syntax, effectiveParamType, _diagnostics)
            );
            parameters.Add(pSymbol);
        }

        ctorSymbol.SetParameters(parameters);
        SemanticModel.RegisterMethodSymbol(ctorDecl, ctorSymbol);

        var methodBinder = new MethodBinder(ctorSymbol, this);

        if (ctorDecl.Initializer is { } initializerSyntax)
        {
            ctorSymbol.MarkConstructorInitializerSyntax();

            if (isStatic)
            {
                _diagnostics.ReportConstructorInitializerNotAllowedOnStaticConstructor(initializerSyntax.Keyword.GetLocation());
            }
            // Instance initializer overload resolution runs after member registration, when
            // source base members have been declared (including forward declarations).
        }

        return methodBinder;
    }

    public MethodBinder BindInitDeclaration(ParameterlessConstructorDeclarationSyntax initDecl)
    {
        ReportPartialModifierNotSupported(initDecl.Modifiers, "init", _containingType.Name);
        ReportRedundantPublicModifierIfNeeded(initDecl.Modifiers);

        var isStatic = initDecl.Modifiers.Any(m => m.Kind == SyntaxKind.StaticKeyword);
        ReportInstanceMemberInStaticTypeIfNeeded(
            isStatic,
            "init",
            initDecl.GetLocation());

        var target = ResolveLifecycleInitTargetConstructor(initDecl, isStatic);
        SemanticModel.RegisterMethodSymbol(initDecl, target);
        return new MethodBinder(target, this);
    }

    public MethodBinder BindInitBlockDeclaration(InitializerBlockDeclarationSyntax initBlockDecl)
    {
        ReportPartialModifierNotSupported(initBlockDecl.Modifiers, "primary initializer", _containingType.Name);

        foreach (var modifier in initBlockDecl.Modifiers)
        {
            if (modifier.Kind != SyntaxKind.UnsafeKeyword)
            {
                _diagnostics.ReportModifierNotValidOnMember(
                    modifier.Text,
                    "primary initializer",
                    _containingType.Name,
                    modifier.GetLocation());
            }
        }

        if (!TypeDeclaresPrimaryConstructor())
            _diagnostics.ReportPrimaryInitializerRequiresPrimaryConstructor(initBlockDecl.GetLocation());

        if (initBlockDecl.Parent is TypeDeclarationSyntax ownerTypeDecl)
        {
            static bool IsSameInitBlock(MemberDeclarationSyntax member, InitializerBlockDeclarationSyntax target)
                => member.Kind == target.Kind &&
                   member.SyntaxTree == target.SyntaxTree &&
                   member.Span.Start == target.Span.Start &&
                   member.Span.Length == target.Span.Length;

            if (ownerTypeDecl.Members.FirstOrDefault() is not { } firstMember || !IsSameInitBlock(firstMember, initBlockDecl))
                _diagnostics.ReportPrimaryInitializerMustBeFirstMember(initBlockDecl.GetLocation());

            var hasPreviousPrimaryInitBlock = false;
            foreach (var member in ownerTypeDecl.Members)
            {
                if (IsSameInitBlock(member, initBlockDecl))
                    break;

                if (member is InitializerBlockDeclarationSyntax)
                {
                    hasPreviousPrimaryInitBlock = true;
                    break;
                }
            }

            if (hasPreviousPrimaryInitBlock)
                _diagnostics.ReportPrimaryInitializerOnlyOneAllowed(initBlockDecl.GetLocation());
        }

        var target = ResolvePrimaryInitializerTargetConstructor(initBlockDecl);
        return new MethodBinder(target, this);
    }

    public MethodBinder BindFinallyDeclaration(FinallyDeclarationSyntax finalDecl)
    {
        ReportPartialModifierNotSupported(finalDecl.Modifiers, "finally", _containingType.Name);
        ReportRedundantPublicModifierIfNeeded(finalDecl.Modifiers);

        var existingFinalizer = _containingType.GetMembers("Finalize")
            .OfType<MethodSymbol>()
            .FirstOrDefault(m => m.MethodKind == MethodKind.Destructor);

        if (existingFinalizer is SourceMethodSymbol existingSourceFinalizer)
        {
            if (IsSameEffectiveDeclaration(existingSourceFinalizer, finalDecl))
                return new MethodBinder(existingSourceFinalizer, this);

            _diagnostics.ReportTypeAlreadyDefinesMember(
                _containingType.Name,
                "finally",
                finalDecl.GetLocation());
            return new MethodBinder(existingSourceFinalizer, this);
        }

        var finalizerSymbol = new SourceMethodSymbol(
            "Finalize",
            Compilation.GetSpecialType(SpecialType.System_Unit),
            ImmutableArray<SourceParameterSymbol>.Empty,
            _containingType,
            _containingType,
            CurrentNamespace!.AsSourceNamespace(),
            [finalDecl.GetLocation()],
            [finalDecl.GetReference()],
            isStatic: false,
            methodKind: MethodKind.Destructor,
            isOverride: true,
            declaredAccessibility: Accessibility.ProtectedAndProtected);

        return new MethodBinder(finalizerSymbol, this);
    }

    private SourceMethodSymbol ResolveLifecycleInitTargetConstructor(ParameterlessConstructorDeclarationSyntax initDecl, bool isStatic)
    {
        var methodKind = isStatic ? MethodKind.StaticConstructor : MethodKind.Constructor;
        var existing = _containingType.GetMembers()
            .OfType<MethodSymbol>()
            .FirstOrDefault(m => m.MethodKind == methodKind && m.Parameters.Length == 0);

        if (existing is SourceMethodSymbol existingSource)
            return existingSource;

        var defaultAccessibility = GetDefaultMemberAccessibility();
        var initAccessibility = AccessibilityUtilities.DetermineAccessibility(initDecl.Modifiers, defaultAccessibility);
        if (isStatic)
            initAccessibility = Accessibility.Private;

        return new SourceMethodSymbol(
            isStatic ? ".cctor" : ".ctor",
            Compilation.GetSpecialType(SpecialType.System_Unit),
            ImmutableArray<SourceParameterSymbol>.Empty,
            _containingType,
            _containingType,
            CurrentNamespace!.AsSourceNamespace(),
            [initDecl.GetLocation()],
            [initDecl.GetReference()],
            isStatic: isStatic,
            methodKind: methodKind,
            declaredAccessibility: initAccessibility);
    }

    private SourceMethodSymbol ResolvePrimaryInitializerTargetConstructor(InitializerBlockDeclarationSyntax initBlockDecl)
    {
        var primaryConstructor = _containingType.GetMembers()
            .OfType<MethodSymbol>()
            .FirstOrDefault(static m =>
                m.MethodKind == MethodKind.Constructor &&
                m.DeclaringSyntaxReferences.Any(static r => r.GetSyntax() is TypeDeclarationSyntax { ParameterList: not null }));

        if (primaryConstructor is SourceMethodSymbol primarySource)
            return primarySource;

        return new SourceMethodSymbol(
            ".ctor",
            Compilation.GetSpecialType(SpecialType.System_Unit),
            ImmutableArray<SourceParameterSymbol>.Empty,
            _containingType,
            _containingType,
            CurrentNamespace!.AsSourceNamespace(),
            [initBlockDecl.GetLocation()],
            [initBlockDecl.GetReference()],
            isStatic: false,
            methodKind: MethodKind.Constructor,
            declaredAccessibility: GetDefaultMemberAccessibility());
    }

    private bool TypeDeclaresPrimaryConstructor()
    {
        if (_containingType is SourceNamedTypeSymbol sourceType)
            return sourceType.HasPrimaryConstructorSyntax;

        return _containingType.DeclaringSyntaxReferences
            .Select(static r => r.GetSyntax())
            .OfType<TypeDeclarationSyntax>()
            .Any(static d => d.ParameterList is not null);
    }

    public DelegateDeclarationBinder BindDelegateDeclaration(DelegateDeclarationSyntax delegateDecl)
    {
        ReportMemberNameMatchesContainingTypeIfNeeded(delegateDecl.Identifier.ValueText, delegateDecl.Identifier.GetLocation());
        ReportPartialModifierNotSupported(delegateDecl.Modifiers, "delegate", delegateDecl.Identifier.ValueText);
        var declared = BindDelegateSymbol(delegateDecl);
        var delegateSymbol = declared as SourceNamedTypeSymbol;

        if (delegateSymbol is null)
        {
            var delegateAccessibility = AccessibilityUtilities.DetermineAccessibility(
                delegateDecl.Modifiers,
                AccessibilityUtilities.GetDefaultTypeAccessibility(_containingType));

            // If the delegate symbol wasn't registered (or we're binding against metadata),
            // fall back to a synthesized container so we can keep producing diagnostics.
            delegateSymbol = new SourceNamedTypeSymbol(
                delegateDecl.Identifier.ValueText,
                Compilation.GetSpecialType(SpecialType.System_MulticastDelegate)!,
                TypeKind.Delegate,
                _containingType,
                _containingType,
                CurrentNamespace!.AsSourceNamespace(),
                [delegateDecl.GetLocation()],
                [delegateDecl.GetReference()],
                isSealed: true,
                isAbstract: true,
                isStatic: false,
                declaredAccessibility: delegateAccessibility);
        }

        var binder = new DelegateDeclarationBinder(this, delegateSymbol, delegateDecl);
        binder.EnsureTypeParameterConstraintTypesResolved(delegateSymbol.TypeParameters);
        ValidateTypeParameterConstraintAccessibility(
            delegateSymbol.TypeParameters,
            delegateSymbol.DeclaredAccessibility,
            delegateSymbol.ContainingType,
            "delegate",
            delegateSymbol.ToDisplayStringKeywordAware(TypeNameDiagnosticFormat),
            _diagnostics);
        EnsureDelegateMembers(delegateSymbol, delegateDecl, binder);
        return binder;
    }

    private void EnsureDelegateMembers(SourceNamedTypeSymbol delegateSymbol, DelegateDeclarationSyntax delegateDecl, Binder binder)
    {
        // Declaration discovery and completion can visit the same delegate.
        // Its runtime members are already owned by the source symbol.
        if (delegateSymbol.GetDeclaredMembersWithoutEnsuring("Invoke").OfType<MethodSymbol>().FirstOrDefault() is { } existingInvoke)
        {
            ValidateDelegateSignatureAccessibility(delegateSymbol, delegateDecl, existingInvoke, _diagnostics);
            return;
        }

        var unitType = Compilation.GetSpecialType(SpecialType.System_Unit);
        var intPtrType = Compilation.GetSpecialType(SpecialType.System_IntPtr);
        var objectType = Compilation.GetSpecialType(SpecialType.System_Object);

        void RegisterMember(SourceNamedTypeSymbol owner, Symbol member)
        {
            if (!owner.GetMembers().Any(m => SymbolEqualityComparer.Default.Equals(m, member)))
                owner.AddMember(member);
        }

        // .ctor(object, IntPtr)
        var ctor = new SourceMethodSymbol(
            ".ctor",
            unitType!,
            ImmutableArray<SourceParameterSymbol>.Empty,
            delegateSymbol,
            delegateSymbol,
            CurrentNamespace.AsSourceNamespace(),
            new[] { delegateDecl.GetLocation() },
            Array.Empty<SyntaxReference>(),
            isStatic: false,
            methodKind: MethodKind.Constructor,
            declaredAccessibility: Accessibility.Public);

        var ctorParams = ImmutableArray.Create(
                   new SourceParameterSymbol(
                       "object",
                       objectType!,
                       ctor,
                       delegateSymbol,
                       CurrentNamespace.AsSourceNamespace(),
                       new[] { delegateDecl.GetLocation() },
                       Array.Empty<SyntaxReference>(),
                       RefKind.None),
                   new SourceParameterSymbol(
                       "method",
                       intPtrType!,
                       ctor,
                       delegateSymbol,
                       CurrentNamespace.AsSourceNamespace(),
                       new[] { delegateDecl.GetLocation() },
                       Array.Empty<SyntaxReference>(),
                       RefKind.None));

        ctor.SetParameters(ctorParams);
        RegisterMember(delegateSymbol, ctor);

        // Invoke
        var returnType = delegateDecl.ReturnType is null
            ? unitType!
            : ResolveTypeSyntaxForSignature(binder, delegateDecl.ReturnType.Type, RefKind.None);

        ValidateTypeAccessibility(
            returnType,
            delegateSymbol.DeclaredAccessibility,
            delegateSymbol.ContainingType,
            "delegate",
            delegateSymbol.ToDisplayStringKeywordAware(TypeNameDiagnosticFormat),
            "return",
            _diagnostics,
            delegateDecl.ReturnType?.Type.GetLocation() ?? delegateDecl.Identifier.GetLocation());

        var invoke = new SourceMethodSymbol(
            "Invoke",
            returnType,
            ImmutableArray<SourceParameterSymbol>.Empty,
            delegateSymbol,
            delegateSymbol,
            CurrentNamespace.AsSourceNamespace(),
            new[] { delegateDecl.GetLocation() },
            Array.Empty<SyntaxReference>(),
            isStatic: false,
            methodKind: MethodKind.Ordinary,
            declaredAccessibility: Accessibility.Public);

        var invokeParams = ImmutableArray.CreateBuilder<SourceParameterSymbol>(delegateDecl.ParameterList.Parameters.Count);
        foreach (var p in delegateDecl.ParameterList.Parameters)
        {
            var refKind = ParameterSyntaxUtilities.GetRefKind(p);
            var typeSyntax = p.TypeAnnotation!.Type;
            var pType = ResolveParameterTypeSyntaxForSignature(binder, typeSyntax, refKind);
            pType = NormalizeVarParamsParameterType(
                Compilation, p, pType, p.Identifier.ValueText, _diagnostics, out var isVarParams);

            ValidateTypeAccessibility(
                pType,
                delegateSymbol.DeclaredAccessibility,
                delegateSymbol.ContainingType,
                "delegate",
                delegateSymbol.ToDisplayStringKeywordAware(TypeNameDiagnosticFormat),
                $"parameter '{p.Identifier.ValueText}'",
                _diagnostics,
                typeSyntax.GetLocation());

            invokeParams.Add(new SourceParameterSymbol(
                p.Identifier.ValueText,
                pType,
                invoke,
                delegateSymbol,
                CurrentNamespace.AsSourceNamespace(),
                new[] { p.GetLocation() },
                new[] { p.GetReference() },
                refKind,
                isMutable: refKind is RefKind.Ref or RefKind.Out,
                isVarParams: isVarParams,
                scopedKind: ParameterSyntaxUtilities.GetScopedKind(p, pType, _diagnostics)));
        }

        invoke.SetParameters(invokeParams.ToImmutable());
        RegisterMember(delegateSymbol, invoke);
    }

    private void CheckForDuplicateSignature(string searchName, string displayName, (TypeSymbol type, RefKind refKind)[] parameters, Location location, SyntaxNode? currentDeclaration, int arity = 0, TypeSymbol? conversionReturnType = null)
    {
        foreach (var method in _containingType.GetMembers(searchName).OfType<MethodSymbol>())
        {
            if (method.Arity != arity || method is SourceMethodSymbol { IsSignatureSkeleton: true })
                continue;

            if (currentDeclaration is not null &&
                IsSameEffectiveDeclaration(method, currentDeclaration))
                continue;

            if (currentDeclaration is MethodDeclarationSyntax currentMethod &&
                currentMethod.Modifiers.Any(static modifier => modifier.Kind == SyntaxKind.PartialKeyword) &&
                IsPartialMethodCounterpart(method, currentMethod))
            {
                continue;
            }

            if (SignaturesMatch(method, parameters) &&
                (conversionReturnType is null || SymbolEqualityComparer.Default.Equals(method.ReturnType, conversionReturnType)))
            {
                _diagnostics.ReportTypeAlreadyDefinesMember(_containingType.Name, displayName, location);
                break;
            }
        }
    }

    private static bool IsPartialMethodCounterpart(MethodSymbol method, MethodDeclarationSyntax currentMethod)
    {
        var currentHasBody = currentMethod.Body is not null || currentMethod.ExpressionBody is not null;

        foreach (var reference in method.DeclaringSyntaxReferences)
        {
            if (reference.GetSyntax() is not MethodDeclarationSyntax candidate)
                continue;

            if (!candidate.Modifiers.Any(static modifier => modifier.Kind == SyntaxKind.PartialKeyword))
                continue;

            var candidateHasBody = candidate.Body is not null || candidate.ExpressionBody is not null;
            if (candidateHasBody != currentHasBody)
                return true;
        }

        return false;
    }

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

    private bool TryMergePartialMethodDeclaration(
        string searchName,
        string methodName,
        MethodDeclarationSyntax methodDecl,
        SourceMethodSymbol methodSymbol,
        MethodBinder methodBinder,
        (TypeSymbol type, RefKind refKind)[] signatureArray,
        bool hasImplementationBody,
        out MethodBinder mergedMethodBinder)
    {
        mergedMethodBinder = methodBinder;

        var existingPartial = _containingType.GetMembers(searchName)
            .OfType<SourceMethodSymbol>()
            .FirstOrDefault(candidate =>
                !ReferenceEquals(candidate, methodSymbol) &&
                candidate.IsPartialMember &&
                candidate.TypeParameters.Length == methodSymbol.TypeParameters.Length &&
                SignaturesMatch(candidate, signatureArray) &&
                TypesMatchForExplicitImplementation(candidate.ReturnType, methodSymbol.ReturnType));

        if (existingPartial is null)
            return false;

        if (hasImplementationBody ? existingPartial.HasPartialImplementation : existingPartial.HasPartialDefinition)
            return false;

        if (!ReferenceEquals(existingPartial, methodSymbol))
        {
            RefSafetyContractAnalyzer.ReportMismatchedPartialParameters(
                existingPartial.Parameters.Select(static parameter => parameter.ScopedKind).ToImmutableArray(),
                methodSymbol,
                methodDecl.ParameterList?.Parameters ?? default,
                _diagnostics);
        }

        if (_containingType is SourceNamedTypeSymbol containingSourceType)
            containingSourceType.RemoveMember(methodSymbol);

        existingPartial.AddDeclaration(
            methodDecl.GetLocation(),
            methodDecl.GetReference(),
            preferAsPrimary: hasImplementationBody && !existingPartial.HasPartialImplementation);

        if (hasImplementationBody)
        {
            existingPartial.SetReturnType(methodSymbol.ReturnType);
            existingPartial.SetParameters(methodSymbol.Parameters.OfType<SourceParameterSymbol>());
            existingPartial.UpdateModifiers(methodSymbol.IsVirtual, methodSymbol.IsOverride, methodSymbol.IsFinal, methodSymbol.IsAbstract);
            existingPartial.SetContainsAwait(methodSymbol.ContainsAwait);

            if (methodSymbol.OverriddenMethod is not null)
                existingPartial.SetOverriddenMethod(methodSymbol.OverriddenMethod);

            if (!methodSymbol.ExplicitInterfaceImplementations.IsDefaultOrEmpty)
                existingPartial.SetExplicitInterfaceImplementations(methodSymbol.ExplicitInterfaceImplementations);

            existingPartial.MarkAsPartialImplementation();
        }
        else
        {
            existingPartial.MarkAsPartialDefinition();
        }

        existingPartial.MarkSignatureBindingComplete();

        mergedMethodBinder = new MethodBinder(existingPartial, this);
        mergedMethodBinder.EnsureTypeParameterConstraintTypesResolved(existingPartial.TypeParameters);
        return true;
    }

    private void ReportMemberNameMatchesContainingTypeIfNeeded(string memberName, Location location)
    {
        if (string.Equals(memberName, _containingType.Name, StringComparison.Ordinal))
            _diagnostics.ReportMemberNameCannotMatchContainingType(memberName, _containingType.Name, location);
    }

    private static bool SignaturesMatch(MethodSymbol existing, (TypeSymbol type, RefKind refKind)[] parameters)
    {
        if (existing.Parameters.Length != parameters.Length)
            return false;

        for (int i = 0; i < parameters.Length; i++)
        {
            var existingParam = existing.Parameters[i];
            var newParam = parameters[i];

            if (existingParam.RefKind != newParam.refKind)
                return false;

            var existingType = StripNullableReference(existingParam.Type);
            var newType = StripNullableReference(newParam.type);

            if (!SymbolEqualityComparer.Default.Equals(existingType, newType))
                return false;
        }

        return true;
    }

    private static TypeSymbol StripNullableReference(TypeSymbol type)
    {
        if (type is NullableTypeSymbol nt && !nt.UnderlyingType.IsValueType)
            return StripNullableReference(nt.UnderlyingType);

        return type;
    }

    public Dictionary<AccessorDeclarationSyntax, Binder> BindEventDeclaration(EventDeclarationSyntax eventDecl)
    {
        var eventType = ResolveTypeSyntaxForSignature(this, eventDecl.Type.Type, RefKind.None);
        var modifiers = eventDecl.Modifiers;
        ReportOpenMemberModifier(modifiers, "event", eventDecl.Identifier.ValueText);
        ReportRedundantPublicModifierIfNeeded(modifiers);
        var hasStaticModifier = modifiers.Any(m => m.Kind == SyntaxKind.StaticKeyword);
        var isStatic = hasStaticModifier;
        var isAbstract = modifiers.Any(m => m.Kind == SyntaxKind.AbstractKeyword);
        var isVirtual = modifiers.Any(m => m.Kind == SyntaxKind.VirtualKeyword);
        var isOverride = modifiers.Any(m => m.Kind == SyntaxKind.OverrideKeyword);
        var isSealed = modifiers.Any(m => m.Kind is SyntaxKind.SealedKeyword or SyntaxKind.FinalKeyword);
        var isPartial = modifiers.Any(m => m.Kind == SyntaxKind.PartialKeyword);
        var hasNewModifier = modifiers.Any(m => m.Kind == SyntaxKind.NewKeyword);
        var defaultAccessibility = GetDefaultMemberAccessibility();
        var eventAccessibility = AccessibilityUtilities.DetermineAccessibility(modifiers, defaultAccessibility);
        var explicitInterfaceSpecifier = eventDecl.ExplicitInterfaceSpecifier;
        var identifierToken = ResolveExplicitInterfaceIdentifier(eventDecl.Identifier, explicitInterfaceSpecifier);
        var eventName = identifierToken.ValueText;
        ReportMemberNameMatchesContainingTypeIfNeeded(eventName, identifierToken.GetLocation());
        var metadataName = eventName;
        NamedTypeSymbol? explicitInterfaceType = null;
        string? explicitInterfaceMetadataName = null;
        EventSymbol? explicitInterfaceEvent = null;

        var isExtensionContainer = IsExtensionContainer;
        var isExtensionMember = isExtensionContainer && !hasStaticModifier;
        var isPartialDefinitionSyntax = IsPartialEventDefinitionSyntax(eventDecl);
        var isPartialImplementationSyntax = IsPartialEventImplementationSyntax(eventDecl);

        if (isPartial && _containingType is not SourceNamedTypeSymbol { HasPartialModifier: true })
        {
            _diagnostics.ReportPartialEventRequiresPartialType(
                eventName,
                identifierToken.GetLocation());
        }

        if (isExtensionContainer)
        {
            isAbstract = false;
            isVirtual = false;
            isOverride = false;
            isSealed = false;
            eventAccessibility = modifiers.Any(m => m.Kind == SyntaxKind.InternalKeyword)
                ? Accessibility.Internal
                : Accessibility.Public;

            if (isExtensionMember)
                isStatic = false;
        }

        if (isPartial)
        {
            if (isExtensionContainer)
                _diagnostics.ReportModifierNotValidOnMember("partial", "extension event", eventName, identifierToken.GetLocation());

            if (_containingType.TypeKind == TypeKind.Interface)
                _diagnostics.ReportModifierNotValidOnMember("partial", "interface event", eventName, identifierToken.GetLocation());

            if (explicitInterfaceSpecifier is not null)
                _diagnostics.ReportModifierNotValidOnMember("partial", "explicit interface event", eventName, identifierToken.GetLocation());

            if (isAbstract)
                _diagnostics.ReportModifierNotValidOnMember("partial", "abstract event", eventName, identifierToken.GetLocation());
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
            eventName,
            identifierToken.GetLocation());

        ValidateInheritanceModifiers(
            ref isAbstract,
            ref isVirtual,
            ref isOverride,
            ref isSealed,
            isStatic,
            eventName,
            identifierToken.GetLocation());

        ValidateAbstractMemberInNonAbstractType(
            isAbstract,
            GetMemberDisplayName(eventName),
            identifierToken.GetLocation());

        if (isSealed && !isOverride && _containingType.TypeKind != TypeKind.Interface)
        {
            _diagnostics.ReportSealedMemberMustOverride(eventName, identifierToken.GetLocation());
            isSealed = false;
        }

        if (isStatic && (isVirtual || isOverride))
        {
            if (isVirtual)
                _diagnostics.ReportStaticMemberCannotBeVirtualOrOverride(eventName, "virtual", identifierToken.GetLocation());
            if (isOverride)
                _diagnostics.ReportStaticMemberCannotBeVirtualOrOverride(eventName, "override", identifierToken.GetLocation());

            isVirtual = false;
            isOverride = false;
            isSealed = false;
        }

        if (isVirtual && !isOverride && _containingType.IsClosed && _containingType.TypeKind != TypeKind.Interface)
        {
            _diagnostics.ReportVirtualMemberInClosedType(eventName, _containingType.Name, identifierToken.GetLocation());
            isVirtual = false;
        }

        ValidateTypeAccessibility(
            eventType,
            eventAccessibility,
            "event",
            GetMemberDisplayName(eventName),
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
                GetMemberDisplayName(eventName),
                "receiver",
                _extensionReceiverTypeSyntax.GetLocation());
        }

        if (_containingType.TypeKind == TypeKind.Interface && explicitInterfaceType is null)
        {
            var hasBody = eventDecl.AccessorList is not null &&
                eventDecl.AccessorList.Accessors.All(a => a.Body is not null || a.ExpressionBody is not null);
            isAbstract |= !hasBody && !isStatic;
            ValidateInterfaceMemberAccessibility(eventAccessibility, hasBody,
                isStatic, isAbstract, ref isVirtual, isSealed, eventName, identifierToken.GetLocation());
        }

        var eventSymbol = new SourceEventSymbol(
            eventName,
            eventType,
            _containingType,
            _containingType,
            CurrentNamespace!.AsSourceNamespace(),
            [eventDecl.GetLocation()],
            [eventDecl.GetReference()],
            isStatic: isStatic,
            metadataName: metadataName,
            declaredAccessibility: eventAccessibility);

        if (isExtensionMember)
            eventSymbol.MarkDeclaredInExtension(receiverType);

        if (isPartial)
        {
            if (isPartialImplementationSyntax)
                eventSymbol.MarkAsPartialImplementation();
            else if (isPartialDefinitionSyntax)
                eventSymbol.MarkAsPartialDefinition();
        }

        if (!isExtensionContainer &&
            _containingType.TypeKind != TypeKind.Interface)
        {
            var isAutoEvent = eventDecl.AccessorList is null ||
                eventDecl.AccessorList.Accessors.All(a => a.Body is null && a.ExpressionBody is null);

            if (isAutoEvent)
            {
                var backingField = new SourceFieldSymbol(
                    $"<{eventSymbol.Name}>k__BackingField",
                    eventType,
                    isStatic: isStatic,
                    isMutable: true,
                    isConst: false,
                    constantValue: null,
                    _containingType,
                    _containingType,
                    CurrentNamespace!.AsSourceNamespace(),
                    [eventDecl.GetLocation()],
                    [eventDecl.GetReference()],
                    declaredAccessibility: Accessibility.Private);

                eventSymbol.SetBackingField(backingField);
            }
        }

        MethodSymbol? overriddenAdder = null;
        MethodSymbol? overriddenRemover = null;

        if (isOverride)
        {
            var candidate = FindEventOverrideCandidate(eventName, eventType, isStatic);
            bool overrideValid = true;

            if (candidate is null)
            {
                _diagnostics.ReportOverrideMemberNotFound(eventName, "event", identifierToken.GetLocation());
                overrideValid = false;
            }
            else
            {
                if (candidate.AddMethod is null || !candidate.AddMethod.IsVirtual)
                {
                    _diagnostics.ReportOverrideMemberNotFound(eventName, "event", identifierToken.GetLocation());
                    overrideValid = false;
                }
                else if (candidate.AddMethod.IsFinal)
                {
                    _diagnostics.ReportCannotOverrideSealedMember(eventName, candidate.Name, identifierToken.GetLocation());
                    overrideValid = false;
                }
                else
                {
                    overriddenAdder = candidate.AddMethod;
                }

                if (overrideValid)
                {
                    if (candidate.RemoveMethod is null || !candidate.RemoveMethod.IsVirtual)
                    {
                        _diagnostics.ReportOverrideMemberNotFound(eventName, "event", identifierToken.GetLocation());
                        overrideValid = false;
                    }
                    else if (candidate.RemoveMethod.IsFinal)
                    {
                        _diagnostics.ReportCannotOverrideSealedMember(eventName, candidate.Name, identifierToken.GetLocation());
                        overrideValid = false;
                    }
                    else
                    {
                        overriddenRemover = candidate.RemoveMethod;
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
            var hiddenMember = FindEventOverrideCandidate(eventName, eventType, isStatic);
            ReportMemberHidingIfNeeded(hiddenMember, eventName, hasNewModifier, identifierToken.GetLocation());
        }

        var duplicateEvent = _containingType.GetMembers(eventName)
            .OfType<EventSymbol>()
            .FirstOrDefault(e =>
                !ReferenceEquals(e, eventSymbol) &&
                !IsSameEffectiveDeclaration(e, eventDecl) &&
                e.IsStatic == isStatic &&
                TypesMatchForExplicitImplementation(e.Type, eventType));

        if (duplicateEvent is not null &&
            (!isPartial ||
             duplicateEvent is not SourceEventSymbol { IsPartialMember: true } duplicatePartial ||
             !CanMergePartialEventCandidate(duplicatePartial, isPartialDefinitionSyntax, isPartialImplementationSyntax)))
        {
            _diagnostics.ReportTypeAlreadyDefinesMember(_containingType.Name, eventName, identifierToken.GetLocation());
        }

        var binders = new Dictionary<AccessorDeclarationSyntax, Binder>();
        SourceMethodSymbol? addMethod = null;
        SourceMethodSymbol? removeMethod = null;
        var explicitAccessorPrefix = explicitInterfaceMetadataName is not null
            ? explicitInterfaceMetadataName + "."
            : string.Empty;

        if (eventDecl.AccessorList is not null)
        {
            foreach (var accessor in eventDecl.AccessorList.Accessors)
            {
                bool isAdd = accessor.Kind == SyntaxKind.AddAccessorDeclaration;
                bool isRemove = accessor.Kind == SyntaxKind.RemoveAccessorDeclaration;

                if (!isAdd && !isRemove)
                    continue;

                var name = explicitAccessorPrefix + (isAdd ? "add_" : "remove_") + eventSymbol.Name;
                var accessorOverride = isOverride && (isAdd ? overriddenAdder is not null : overriddenRemover is not null);
                var accessorVirtual = accessorOverride || isVirtual;
                var accessorSealed = isSealed && (accessorOverride || _containingType.TypeKind == TypeKind.Interface);

                if (isAbstract && (accessor.Body is not null || accessor.ExpressionBody is not null))
                {
                    _diagnostics.ReportAbstractMemberCannotHaveBody(name, identifierToken.GetLocation());
                }

                var methodSymbol = new SourceMethodSymbol(
                    name,
                    Compilation.GetSpecialType(SpecialType.System_Unit),
                    ImmutableArray<SourceParameterSymbol>.Empty,
                    eventSymbol,
                    _containingType,
                    CurrentNamespace!.AsSourceNamespace(),
                    [accessor.GetLocation()],
                    [accessor.GetReference()],
                    isStatic: isStatic || isExtensionContainer,
                    methodKind: isAdd ? MethodKind.EventAdd : MethodKind.EventRemove,
                    isAsync: false,
                    isVirtual: accessorVirtual,
                    isOverride: accessorOverride,
                    isSealed: accessorSealed,
                    isAbstract: isAbstract,
                    declaredAccessibility: eventAccessibility);

                if (isExtensionMember)
                    methodSymbol.MarkDeclaredInExtension();

                if (isExtensionMember)
                {
                    var extensionTypeParameters = CreateExtensionTypeParameters(methodSymbol);
                    if (!extensionTypeParameters.IsDefaultOrEmpty)
                        methodSymbol.SetTypeParameters(extensionTypeParameters);
                }

                MethodBinder? binder = null;
                TypeSymbol? receiverTypeForAccessor = receiverType;
                if (isExtensionMember && _extensionReceiverTypeSyntax is not null)
                {
                    binder = new MethodBinder(methodSymbol, this);
                    receiverTypeForAccessor = ResolveTypeSyntaxForSignature(binder, _extensionReceiverTypeSyntax, RefKind.None);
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

                parameters.Add(new SourceParameterSymbol(
                    "value",
                    eventType,
                    methodSymbol,
                    _containingType,
                    CurrentNamespace!.AsSourceNamespace(),
                    [accessor.GetLocation()],
                    [accessor.GetReference()]));

                methodSymbol.SetParameters(parameters);

                if (explicitInterfaceType is not null && explicitInterfaceEvent is not null)
                {
                    var interfaceAccessor = isAdd
                        ? explicitInterfaceEvent.AddMethod
                        : explicitInterfaceEvent.RemoveMethod;

                    if (interfaceAccessor is not null)
                    {
                        methodSymbol.SetExplicitInterfaceImplementations(ImmutableArray.Create(interfaceAccessor));
                    }
                    else
                    {
                        _diagnostics.ReportExplicitInterfaceMemberNotFound(
                            explicitInterfaceType.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat),
                            eventName,
                            accessor.Keyword.GetLocation());
                    }
                }

                if (accessorOverride)
                {
                    var overriddenMethod = isAdd ? overriddenAdder : overriddenRemover;
                    if (overriddenMethod is not null)
                        methodSymbol.SetOverriddenMethod(overriddenMethod);
                }

                binder ??= new MethodBinder(methodSymbol, this);
                var bodyBinder = new MethodBodyBinder(methodSymbol, binder);
                binders[accessor] = bodyBinder;

                if (isAdd)
                    addMethod = methodSymbol;
                else
                    removeMethod = methodSymbol;
            }
        }
        else
        {
            var addName = explicitAccessorPrefix + "add_" + eventSymbol.Name;
            var removeName = explicitAccessorPrefix + "remove_" + eventSymbol.Name;
            var accessorVirtual = isOverride || isVirtual;
            var accessorSealed = isOverride && isSealed;

            var addMethodSymbol = new SourceMethodSymbol(
                addName,
                Compilation.GetSpecialType(SpecialType.System_Unit),
                ImmutableArray<SourceParameterSymbol>.Empty,
                eventSymbol,
                _containingType,
                CurrentNamespace!.AsSourceNamespace(),
                [eventDecl.GetLocation()],
                [eventDecl.GetReference()],
                isStatic: isStatic || isExtensionContainer,
                methodKind: MethodKind.EventAdd,
                isAsync: false,
                isVirtual: accessorVirtual,
                isOverride: isOverride,
                isSealed: accessorSealed,
                isAbstract: isAbstract,
                declaredAccessibility: eventAccessibility);

            var removeMethodSymbol = new SourceMethodSymbol(
                removeName,
                Compilation.GetSpecialType(SpecialType.System_Unit),
                ImmutableArray<SourceParameterSymbol>.Empty,
                eventSymbol,
                _containingType,
                CurrentNamespace!.AsSourceNamespace(),
                [eventDecl.GetLocation()],
                [eventDecl.GetReference()],
                isStatic: isStatic || isExtensionContainer,
                methodKind: MethodKind.EventRemove,
                isAsync: false,
                isVirtual: accessorVirtual,
                isOverride: isOverride,
                isSealed: accessorSealed,
                isAbstract: isAbstract,
                declaredAccessibility: eventAccessibility);

            if (isExtensionMember)
            {
                addMethodSymbol.MarkDeclaredInExtension();
                removeMethodSymbol.MarkDeclaredInExtension();
            }

            var parameters = new List<SourceParameterSymbol>();
            if (isExtensionMember && receiverType is not null && _extensionReceiverTypeSyntax is not null)
            {
                var receiverNamespace = CurrentNamespace!.AsSourceNamespace();
                var selfParameter = new SourceParameterSymbol(
                    "self",
                    receiverType,
                    addMethodSymbol,
                    _containingType,
                    receiverNamespace,
                    [_extensionReceiverTypeSyntax.GetLocation()],
                    [_extensionReceiverTypeSyntax.GetReference()]);
                parameters.Add(selfParameter);
            }

            parameters.Add(new SourceParameterSymbol(
                "value",
                eventType,
                addMethodSymbol,
                _containingType,
                CurrentNamespace!.AsSourceNamespace(),
                [eventDecl.GetLocation()],
                [eventDecl.GetReference()]));
            addMethodSymbol.SetParameters(parameters);

            var removeParameters = new List<SourceParameterSymbol>();
            if (isExtensionMember && receiverType is not null && _extensionReceiverTypeSyntax is not null)
            {
                var receiverNamespace = CurrentNamespace!.AsSourceNamespace();
                var selfParameter = new SourceParameterSymbol(
                    "self",
                    receiverType,
                    removeMethodSymbol,
                    _containingType,
                    receiverNamespace,
                    [_extensionReceiverTypeSyntax.GetLocation()],
                    [_extensionReceiverTypeSyntax.GetReference()]);
                removeParameters.Add(selfParameter);
            }

            removeParameters.Add(new SourceParameterSymbol(
                "value",
                eventType,
                removeMethodSymbol,
                _containingType,
                CurrentNamespace!.AsSourceNamespace(),
                [eventDecl.GetLocation()],
                [eventDecl.GetReference()]));
            removeMethodSymbol.SetParameters(removeParameters);

            if (explicitInterfaceType is not null && explicitInterfaceEvent is not null)
            {
                if (explicitInterfaceEvent.AddMethod is not null)
                    addMethodSymbol.SetExplicitInterfaceImplementations(ImmutableArray.Create(explicitInterfaceEvent.AddMethod));
                if (explicitInterfaceEvent.RemoveMethod is not null)
                    removeMethodSymbol.SetExplicitInterfaceImplementations(ImmutableArray.Create(explicitInterfaceEvent.RemoveMethod));
            }

            if (isOverride)
            {
                if (overriddenAdder is not null)
                    addMethodSymbol.SetOverriddenMethod(overriddenAdder);
                if (overriddenRemover is not null)
                    removeMethodSymbol.SetOverriddenMethod(overriddenRemover);
            }

            addMethod = addMethodSymbol;
            removeMethod = removeMethodSymbol;
        }

        eventSymbol.SetAccessors(addMethod, removeMethod);

        if (isPartial)
        {
            if (TryMergePartialEventDeclaration(
                    eventDecl,
                    eventSymbol,
                    addMethod,
                    removeMethod,
                    isPartialDefinitionSyntax,
                    isPartialImplementationSyntax))
            {
                return binders;
            }

        }

        return binders;
    }

    private bool TryMergePartialEventDeclaration(
        EventDeclarationSyntax eventDecl,
        SourceEventSymbol eventSymbol,
        SourceMethodSymbol? addMethod,
        SourceMethodSymbol? removeMethod,
        bool isDefinitionSyntax,
        bool isImplementationSyntax)
    {
        var existingPartial = _containingType.GetMembers(eventSymbol.Name)
            .OfType<SourceEventSymbol>()
            .FirstOrDefault(candidate =>
                !ReferenceEquals(candidate, eventSymbol) &&
                candidate.IsPartialMember &&
                candidate.IsStatic == eventSymbol.IsStatic &&
                TypesMatchForExplicitImplementation(candidate.Type, eventSymbol.Type));

        if (existingPartial is null || !CanMergePartialEventCandidate(existingPartial, isDefinitionSyntax, isImplementationSyntax))
            return false;

        if (_containingType is SourceNamedTypeSymbol containingType)
        {
            containingType.RemoveMember(eventSymbol);
            if (addMethod is not null)
                containingType.RemoveMember(addMethod);
            if (removeMethod is not null)
                containingType.RemoveMember(removeMethod);
        }

        existingPartial.AddDeclaration(
            eventDecl.GetLocation(),
            eventDecl.GetReference(),
            preferAsPrimary: isImplementationSyntax && !existingPartial.HasPartialImplementation);
        SemanticModel.RegisterEventSymbol(eventDecl, existingPartial);

        MergePartialAccessor(existingPartial.AddMethod as SourceMethodSymbol, addMethod, preferAsPrimary: isImplementationSyntax);
        MergePartialAccessor(existingPartial.RemoveMethod as SourceMethodSymbol, removeMethod, preferAsPrimary: isImplementationSyntax);

        existingPartial.SetAccessors(
            existingPartial.AddMethod ?? addMethod,
            existingPartial.RemoveMethod ?? removeMethod);

        if (isImplementationSyntax)
            existingPartial.MarkAsPartialImplementation();
        else if (isDefinitionSyntax)
            existingPartial.MarkAsPartialDefinition();

        return true;
    }

    private static bool CanMergePartialEventCandidate(
        SourceEventSymbol eventSymbol,
        bool incomingDefinition,
        bool incomingImplementation)
    {
        if (incomingDefinition && eventSymbol.HasPartialDefinition)
            return false;

        if (incomingImplementation && eventSymbol.HasPartialImplementation)
            return false;

        return true;
    }

    private static bool IsPartialEventDefinitionSyntax(EventDeclarationSyntax eventDecl)
    {
        return eventDecl.AccessorList is null ||
               eventDecl.AccessorList.Accessors.All(accessor => accessor.Body is null && accessor.ExpressionBody is null);
    }

    private static bool IsPartialEventImplementationSyntax(EventDeclarationSyntax eventDecl)
    {
        return eventDecl.AccessorList?.Accessors.Any(accessor => accessor.Body is not null || accessor.ExpressionBody is not null) == true;
    }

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
            var typeSyntax = p.TypeAnnotation!.Type;
            ReportParameterModifierByRefTypeConflictIfNeeded(p);
            var refKind = ParameterSyntaxUtilities.GetRefKind(p);

            var type = ResolveParameterTypeSyntaxForSignature(this, typeSyntax, refKind);
            type = NormalizeVarParamsParameterType(
                Compilation,
                p,
                type,
                p.Identifier.ValueText,
                _diagnostics,
                out var isVarParams);

            var defaultResult = ProcessParameterDefault(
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
            ref isOverride,
            ref isSealed,
            isStatic,
            "Item",
            identifierToken.GetLocation());

        ValidateAbstractMemberInNonAbstractType(
            isAbstract,
            GetMemberDisplayName("Item"),
            identifierToken.GetLocation());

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
                parameter.Syntax.TypeAnnotation!.Type.GetLocation());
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
            var candidate = FindPropertyOverrideCandidate("Item", propertyType, isStatic, isIndexer: true, overrideParameters);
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
            var hiddenMember = FindPropertyOverrideCandidate("Item", propertyType, isStatic, isIndexer: true, overrideParameters);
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
            static Accessibility? GetExplicitAccessorAccessibility(SyntaxTokenList mods)
            {
                return mods.Any(m => m.Kind is SyntaxKind.PublicKeyword or SyntaxKind.PrivateKeyword or
                    SyntaxKind.ProtectedKeyword or SyntaxKind.InternalKeyword)
                    ? AccessibilityUtilities.DetermineAccessibility(mods, Accessibility.Public)
                    : null;
            }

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

                var explicitAccessorAccessibility = GetExplicitAccessorAccessibility(accessor.Modifiers);
                var accessorAccessibility = explicitInterfaceType is not null
                    ? Accessibility.Private
                    : explicitAccessorAccessibility ?? indexerAccessibility;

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
                        extensionBinder is null ? param.Type : ResolveTypeSyntaxForSignature(extensionBinder, param.Syntax.TypeAnnotation!.Type, param.RefKind, extensionOptions),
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
                    binder is null ? param.Type : ResolveTypeSyntaxForSignature(binder, param.Syntax.TypeAnnotation!.Type, param.RefKind, extensionOptions),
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
            if (explicitInterfaceType is not null)
            {
                if (explicitInterfaceProperty?.GetMethod is { } interfaceGetter)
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

    private PropertySymbol? FindPropertyOverrideCandidate(string name, TypeSymbol propertyType, bool isStatic, bool isIndexer, (TypeSymbol type, RefKind refKind)[] parameters)
    {
        for (var baseType = _containingType.BaseType; baseType is not null; baseType = baseType.BaseType)
        {
            SemanticModel.TryEnsureSourceTypeMemberSignatureDeclared(baseType, name, out var lookupType);
            foreach (var property in lookupType.GetMembers(name).OfType<PropertySymbol>())
            {
                // Explicit implementations belong to the interface slot, not the
                // class's overridable member set, even when the simple names match.
                if (!property.ExplicitInterfaceImplementations.IsDefaultOrEmpty)
                    continue;

                if (property.IsIndexer != isIndexer)
                    continue;

                if (property.IsStatic != isStatic)
                    continue;

                var existingType = StripNullableReference(property.Type);
                var newType = StripNullableReference(propertyType);

                if (!SymbolEqualityComparer.Default.Equals(existingType, newType))
                    continue;

                if (isIndexer && !IndexerParametersMatch(property, parameters))
                    continue;

                return property;
            }
        }

        return null;
    }

    private EventSymbol? FindEventOverrideCandidate(string name, TypeSymbol eventType, bool isStatic)
    {
        for (var baseType = _containingType.BaseType; baseType is not null; baseType = baseType.BaseType)
        {
            foreach (var @event in baseType.GetMembers(name).OfType<EventSymbol>())
            {
                if (@event.IsStatic != isStatic)
                    continue;

                var existingType = StripNullableReference(@event.Type);
                var newType = StripNullableReference(eventType);

                if (!SymbolEqualityComparer.Default.Equals(existingType, newType))
                    continue;

                return @event;
            }
        }

        return null;
    }

    private static bool IndexerParametersMatch(PropertySymbol property, (TypeSymbol type, RefKind refKind)[] parameters)
    {
        MethodSymbol? accessor = property.GetMethod ?? property.SetMethod;
        if (accessor is null)
            return false;

        var accessorParameters = accessor.Parameters;
        var compareLength = accessor.MethodKind == MethodKind.PropertySet
            ? accessorParameters.Length - 1
            : accessorParameters.Length;

        if (compareLength != parameters.Length)
            return false;

        for (int i = 0; i < parameters.Length; i++)
        {
            var accessorParam = accessorParameters[i];
            var expected = parameters[i];

            if (accessorParam.RefKind != expected.refKind)
                return false;

            var accessorType = StripNullableReference(accessorParam.Type);
            var expectedType = StripNullableReference(expected.type);

            if (!SymbolEqualityComparer.Default.Equals(accessorType, expectedType))
                return false;
        }

        return true;
    }

    private MethodSymbol? FindOverrideCandidate(
        string name,
        TypeSymbol returnType,
        (TypeSymbol type, RefKind refKind)[] parameters,
        ImmutableArray<TypeParameterSymbol> typeParameters)
    {
        for (var baseType = _containingType.BaseType; baseType is not null; baseType = baseType.BaseType)
        {
            // A partial source base may live in a later syntax tree. Declare the
            // matching signature before deciding that an override does not exist.
            SemanticModel.TryEnsureSourceTypeMemberSignatureDeclared(baseType, name, out var lookupType);
            foreach (var method in lookupType.GetMembers(name).OfType<MethodSymbol>())
            {
                if (method.Arity != typeParameters.Length)
                    continue;

                // Compare generic signatures in the overriding method's type-parameter
                // context. Names and declaring-method identities need not match.
                var signature = method.Arity == 0
                    ? method
                    : method.Construct(typeParameters.Cast<TypeSymbol>().ToArray());
                if (OverrideReturnTypesMatch(signature.ReturnType, returnType) &&
                    SignaturesMatch(signature, parameters))
                    return method;
            }
        }

        return null;
    }

    private bool OverrideReturnTypesMatch(TypeSymbol overriddenReturnType, TypeSymbol overridingReturnType)
    {
        if (overriddenReturnType.TypeKind == TypeKind.Error || overridingReturnType.TypeKind == TypeKind.Error)
            return true;

        if (Compilation.SupportsCovariantMethodReturns &&
            Compilation.IsCovariantMethodReturn(overriddenReturnType, overridingReturnType))
            return true;

        // A stronger reference-return guarantee preserves the inherited CLR signature.
        // Keep value-nullable storage and unrelated return types on the existing path.
        if (overriddenReturnType is NullableTypeSymbol { UnderlyingType.IsReferenceType: true } nullableBase &&
            overridingReturnType.IsReferenceType && !overridingReturnType.IsNullable &&
            TypesMatchForExplicitImplementation(nullableBase.UnderlyingType, overridingReturnType))
            return true;

        var overriddenProjection = overriddenReturnType.GetNullableAbiProjection();
        var overridingProjection = overridingReturnType.GetNullableAbiProjection();

        if (overriddenProjection == NullableAbiProjection.NullableValueType ||
            overridingProjection == NullableAbiProjection.NullableValueType)
        {
            if (overriddenProjection != overridingProjection)
                return false;
        }
        else if (overriddenReturnType.IsNullable != overridingReturnType.IsNullable &&
                 !IsAnnotatedValueTypeProjection(overriddenReturnType) &&
                 !IsAnnotatedValueTypeProjection(overridingReturnType))
        {
            return false;
        }

        overriddenReturnType = GetOverrideAbiType(overriddenReturnType);
        overridingReturnType = GetOverrideAbiType(overridingReturnType);

        if (TypesMatchForExplicitImplementation(overriddenReturnType, overridingReturnType))
            return true;

        return overriddenReturnType.SpecialType == SpecialType.System_Void &&
               overridingReturnType.SpecialType == SpecialType.System_Unit ||
               overriddenReturnType.SpecialType == SpecialType.System_Unit &&
               overridingReturnType.SpecialType == SpecialType.System_Void;
    }

    private static bool IsAnnotatedValueTypeProjection(TypeSymbol type)
        => type is NullableTypeSymbol nullable &&
           nullable.GetNullableAbiProjection() == NullableAbiProjection.AnnotatedUnderlyingType &&
           nullable.UnderlyingType.IsValueType;

    private static TypeSymbol GetOverrideAbiType(TypeSymbol type)
        => type is NullableTypeSymbol nullable &&
           nullable.GetNullableAbiProjection() == NullableAbiProjection.AnnotatedUnderlyingType
            ? nullable.UnderlyingType
            : type;

    private MethodSymbol? FindHidingMethodCandidate(string name, bool isStatic, (TypeSymbol type, RefKind refKind)[] parameters)
    {
        for (var baseType = _containingType.BaseType; baseType is not null; baseType = baseType.BaseType)
        {
            foreach (var method in baseType.GetMembers(name).OfType<MethodSymbol>())
            {
                if (method.IsStatic != isStatic || !AccessibilityUtilities.IsAccessible(method, _containingType))
                    continue;

                if (SignaturesMatch(method, parameters))
                    return method;
            }
        }

        return null;
    }

    private FieldSymbol? FindHidingFieldCandidate(string name, bool isStatic, TypeSymbol fieldType)
    {
        for (var baseType = _containingType.BaseType; baseType is not null; baseType = baseType.BaseType)
        {
            foreach (var field in baseType.GetMembers(name).OfType<FieldSymbol>())
            {
                if (field.IsStatic != isStatic || !AccessibilityUtilities.IsAccessible(field, _containingType))
                    continue;

                var existingType = StripNullableReference(field.Type);
                var newType = StripNullableReference(fieldType);

                if (!SymbolEqualityComparer.Default.Equals(existingType, newType))
                    continue;

                return field;
            }
        }

        return null;
    }

    private void ReportMemberHidingIfNeeded(Symbol? hiddenMember, string memberName, bool hasNewModifier, Location location)
    {
        if (hiddenMember is null || hasNewModifier)
            return;

        _diagnostics.ReportMemberHidesInheritedMember(
            GetMemberDisplayName(memberName),
            GetInheritedMemberDisplayName(hiddenMember),
            location);
    }

    private static string GetInheritedMemberDisplayName(Symbol member)
    {
        if (member.ContainingType is null)
            return member.Name;

        return $"{member.ContainingType.ToDisplayStringKeywordAware(TypeNameDiagnosticFormat)}.{member.Name}";
    }

    private static SyntaxToken ResolveExplicitInterfaceIdentifier(
        SyntaxToken identifier,
        ExplicitInterfaceSpecifierSyntax? explicitInterfaceSpecifier)
    {
        if (identifier.Kind == SyntaxKind.None && explicitInterfaceSpecifier is not null)
            return explicitInterfaceSpecifier.Identifier;

        return identifier;
    }

    internal readonly struct ParameterDefaultEvaluationResult
    {
        public ParameterDefaultEvaluationResult(
            bool hasDefaultSyntax,
            bool success,
            object? value,
            ParameterDefaultEvaluationFailure failure)
        {
            HasDefaultSyntax = hasDefaultSyntax;
            Success = success;
            Value = value;
            Failure = failure;
        }

        public bool HasDefaultSyntax { get; }

        public bool Success { get; }

        public object? Value { get; }

        public ParameterDefaultEvaluationFailure Failure { get; }
    }

    internal enum ParameterDefaultEvaluationFailure
    {
        None,
        NotConstant,
        NotConvertible,
    }

    internal readonly struct ParameterDefaultProcessingResult
    {
        public static readonly ParameterDefaultProcessingResult None = new(false, null);

        public ParameterDefaultProcessingResult(bool hasExplicitDefaultValue, object? explicitDefaultValue)
        {
            HasExplicitDefaultValue = hasExplicitDefaultValue;
            ExplicitDefaultValue = explicitDefaultValue;
        }

        public bool HasExplicitDefaultValue { get; }

        public object? ExplicitDefaultValue { get; }
    }

    internal static ParameterDefaultProcessingResult ProcessParameterDefault(
        ParameterSyntax parameterSyntax,
        TypeSymbol parameterType,
        string parameterName,
        DiagnosticBag diagnostics,
        ref bool seenOptionalParameter, Binder? context = null)
    {
        var evaluation = EvaluateParameterDefaultValue(parameterSyntax.DefaultValue, parameterType, context, diagnostics);

        if (!evaluation.HasDefaultSyntax)
        {
            if (seenOptionalParameter && !IsVarParamsSyntax(parameterSyntax))
            {
                diagnostics.ReportOptionalParameterMustBeTrailing(parameterName, parameterSyntax.Identifier.GetLocation());
            }

            return ParameterDefaultProcessingResult.None;
        }

        seenOptionalParameter = true;

        if (!evaluation.Success)
        {
            var defaultLocation = parameterSyntax.DefaultValue!.Value.GetLocation();

            switch (evaluation.Failure)
            {
                case ParameterDefaultEvaluationFailure.NotConstant:
                    diagnostics.ReportParameterDefaultValueMustBeConstant(parameterName, defaultLocation);
                    break;
                case ParameterDefaultEvaluationFailure.NotConvertible:
                    if (parameterType.TypeKind != TypeKind.Error)
                    {
                        var parameterTypeDisplay = parameterType.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat);
                        diagnostics.ReportParameterDefaultValueCannotConvert(parameterName, parameterTypeDisplay, defaultLocation);
                    }
                    break;
            }

            return ParameterDefaultProcessingResult.None;
        }

        return new ParameterDefaultProcessingResult(true, evaluation.Value);
    }

    internal static ParameterDefaultProcessingResult ProcessParameterDefault(
        EqualsValueClauseSyntax? defaultValue,
        TypeSymbol parameterType,
        string parameterName,
        Location parameterLocation,
        DiagnosticBag diagnostics,
        ref bool seenOptionalParameter,
        bool requireTrailingOptional = true, Binder? context = null)
    {
        var evaluation = EvaluateParameterDefaultValue(defaultValue, parameterType, context, diagnostics);

        if (!evaluation.HasDefaultSyntax)
        {
            if (requireTrailingOptional && seenOptionalParameter)
            {
                diagnostics.ReportOptionalParameterMustBeTrailing(parameterName, parameterLocation);
            }

            return ParameterDefaultProcessingResult.None;
        }

        seenOptionalParameter = true;

        if (!evaluation.Success)
        {
            var defaultLocation = defaultValue!.Value.GetLocation();

            switch (evaluation.Failure)
            {
                case ParameterDefaultEvaluationFailure.NotConstant:
                    diagnostics.ReportParameterDefaultValueMustBeConstant(parameterName, defaultLocation);
                    break;
                case ParameterDefaultEvaluationFailure.NotConvertible:
                    if (parameterType.TypeKind != TypeKind.Error)
                    {
                        var parameterTypeDisplay = parameterType.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat);
                        diagnostics.ReportParameterDefaultValueCannotConvert(parameterName, parameterTypeDisplay, defaultLocation);
                    }
                    break;
            }

            return ParameterDefaultProcessingResult.None;
        }

        return new ParameterDefaultProcessingResult(true, evaluation.Value);
    }

    internal static bool IsVarParamsSyntax(ParameterSyntax parameterSyntax)
        => parameterSyntax.DotDotDotToken.Kind == SyntaxKind.DotDotDotToken ||
           parameterSyntax.ParamsKeyword.Kind == SyntaxKind.ParamsKeyword;

    internal static TypeSymbol NormalizeVarParamsParameterType(
        Compilation compilation,
        ParameterSyntax parameterSyntax,
        TypeSymbol parameterType,
        string parameterName,
        DiagnosticBag diagnostics,
        out bool isVarParams)
    {
        var hasDotMarker = parameterSyntax.DotDotDotToken.Kind == SyntaxKind.DotDotDotToken;
        var hasParamsKeyword = parameterSyntax.ParamsKeyword.Kind == SyntaxKind.ParamsKeyword;

        if (hasDotMarker && hasParamsKeyword)
        {
            diagnostics.ReportVarParamsMarkersAreMutuallyExclusive(parameterName, parameterSyntax.GetLocation());
            isVarParams = false;
            return parameterType;
        }

        isVarParams = hasDotMarker || hasParamsKeyword;
        if (!isVarParams || parameterType.TypeKind == TypeKind.Error)
            return parameterType;

        if (hasParamsKeyword && !IsCollectionLikeType(parameterType))
        {
            diagnostics.ReportParamsKeywordRequiresCollectionType(parameterName, parameterSyntax.GetLocation());
            isVarParams = false;
            return parameterType;
        }

        if (hasDotMarker)
        {
            if (IsCollectionLikeType(parameterType))
                return parameterType;

            var iListType = compilation.GetTypeByMetadataName("System.Collections.Generic.IList`1") as NamedTypeSymbol;
            if (iListType is not null)
                return iListType.Construct(parameterType);

            // Fallback when IList<T> metadata is unavailable.
            return compilation.CreateArrayTypeSymbol(parameterType);
        }

        return parameterType;
    }

    private static bool IsCollectionLikeType(TypeSymbol type)
    {
        // Reference annotations preserve collection identity; nullable value types do not.
        if (!type.IsValueType)
            type = type.GetNonNullableType();

        if (type is ArrayTypeSymbol { Rank: 1 })
            return true;

        if (type is not NamedTypeSymbol namedType)
            return false;

        if (namedType.MetadataName == "IEnumerable`1")
            return true;

        return namedType.AllInterfaces.Any(i => i.MetadataName == "IEnumerable`1");
    }

    private string GetMemberDisplayName(string memberName)
    {
        return _containingType is null
            ? memberName
            : $"{_containingType.ToDisplayStringKeywordAware(TypeNameDiagnosticFormat)}.{memberName}";
    }

    private static string GetMethodKindDisplay(MethodKind methodKind)
    {
        return methodKind switch
        {
            MethodKind.Constructor => "constructor",
            MethodKind.UserDefinedOperator => "operator",
            _ => "method",
        };
    }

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
        foreach (var typeParameter in typeParameters.OfType<SourceTypeParameterSymbol>())
        {
            TypeParameterConstraintAnalyzer.ValidateStructuralConstraints(typeParameter, diagnostics);
            for (var i = 0; i < typeParameter.ConstraintTypes.Length; i++)
            {
                var constraintType = typeParameter.ConstraintTypes[i];
                var location = i < typeParameter.ConstraintTypeReferences.Length &&
                    typeParameter.ConstraintTypeReferences[i].GetSyntax() is TypeSyntax constraintSyntax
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

    internal static ParameterDefaultEvaluationResult EvaluateParameterDefaultValue(
        ParameterSyntax parameterSyntax,
        TypeSymbol parameterType)
        => EvaluateParameterDefaultValue(parameterSyntax.DefaultValue, parameterType);

    internal static ParameterDefaultEvaluationResult EvaluateParameterDefaultValue(
        EqualsValueClauseSyntax? defaultClause,
        TypeSymbol parameterType, Binder? context = null, DiagnosticBag? diagnostics = null)
    {
        if (defaultClause is null)
            return new ParameterDefaultEvaluationResult(false, success: false, value: null, ParameterDefaultEvaluationFailure.None);

        if (defaultClause.Value is DefaultExpressionSyntax)
            return new ParameterDefaultEvaluationResult(
                true,
                success: true,
                value: CreateParameterTypeDefaultValue(parameterType),
                ParameterDefaultEvaluationFailure.None);

        var defaultExpression = defaultClause.Value;
        if (TryEvaluateOptionNoneDefault(defaultExpression, parameterType, out var optionNoneDefault))
            return new ParameterDefaultEvaluationResult(
                true,
                success: true,
                optionNoneDefault,
                ParameterDefaultEvaluationFailure.None);

        if (TryEvaluateTargetTypedEnumDefault(defaultExpression, parameterType, out var enumDefaultValue))
            return new ParameterDefaultEvaluationResult(
                true,
                success: true,
                enumDefaultValue,
                ParameterDefaultEvaluationFailure.None);

        object? rawValue;
        if (context is not null)
        {
            var binder = new BlockBinder(context.ContainingSymbol ?? parameterType, context);
            var bound = binder.BindExpression(defaultExpression);
            var arithmeticError = false;
            foreach (var diagnostic in binder.Diagnostics.AsEnumerable())
                if (diagnostic.Id is "RAV0374" or "RAV0375")
                {
                    diagnostics?.Report(diagnostic);
                    arithmeticError = true;
                }
            if (bound is BoundErrorExpression)
                return new ParameterDefaultEvaluationResult(true, success: false, value: null,
                    arithmeticError ? ParameterDefaultEvaluationFailure.None : ParameterDefaultEvaluationFailure.NotConstant);
            if (!binder.TryEvaluateConstant(bound, defaultExpression, out rawValue))
                return new ParameterDefaultEvaluationResult(true, success: false, value: null, ParameterDefaultEvaluationFailure.NotConstant);
        }
        else if (!ConstantValueEvaluator.TryEvaluate(defaultExpression, out rawValue))
            return new ParameterDefaultEvaluationResult(true, success: false, value: null, ParameterDefaultEvaluationFailure.NotConstant);

        if (!ConstantValueEvaluator.TryConvert(parameterType, rawValue, out var defaultValue))
            return new ParameterDefaultEvaluationResult(true, success: false, value: null, ParameterDefaultEvaluationFailure.NotConvertible);

        return new ParameterDefaultEvaluationResult(true, success: true, defaultValue, ParameterDefaultEvaluationFailure.None);
    }

    private static bool TryEvaluateOptionNoneDefault(
        ExpressionSyntax expression,
        TypeSymbol parameterType,
        out object? value)
    {
        value = null;

        parameterType = UnwrapParameterDefaultType(parameterType);
        if (parameterType is not NamedTypeSymbol { Name: OptionalFacts.TypeName, Arity: 1 } optionType ||
            optionType.ContainingNamespace?.ToMetadataName() != "System" ||
            optionType.TryGetUnion() is null ||
            expression is not MemberBindingExpressionSyntax { Name.Identifier.ValueText: OptionalFacts.NoneCaseName })
        {
            return false;
        }

        value = OptionNoneParameterDefaultValue.Instance;
        return true;
    }

    private static bool TryEvaluateTargetTypedEnumDefault(
        ExpressionSyntax expression,
        TypeSymbol parameterType,
        out object? value)
    {
        value = null;

        var enumType = GetParameterDefaultEnumType(parameterType);
        if (enumType is null)
            return false;

        if (expression is not MemberBindingExpressionSyntax memberBinding)
            return false;

        var memberName = memberBinding.Name.Identifier.ValueText;
        if (string.IsNullOrEmpty(memberName))
            return false;

        var field = enumType.GetMembers(memberName)
            .OfType<FieldSymbol>()
            .FirstOrDefault(static field => field.IsConst && field.ContainingType?.TypeKind == TypeKind.Enum);
        if (field is null)
            return false;

        return ConstantValueEvaluator.TryConvert(parameterType, field.GetConstantValue(), out value);
    }

    private static NamedTypeSymbol? GetParameterDefaultEnumType(TypeSymbol parameterType)
    {
        parameterType = UnwrapParameterDefaultType(parameterType);

        if (parameterType is NullableTypeSymbol nullableType)
            parameterType = UnwrapParameterDefaultType(nullableType.UnderlyingType);

        return parameterType is NamedTypeSymbol { TypeKind: TypeKind.Enum } enumType
            ? enumType
            : null;
    }

    private static TypeSymbol UnwrapParameterDefaultType(TypeSymbol type)
    {
        while (true)
        {
            if (type.IsAlias && type.UnderlyingSymbol is TypeSymbol alias)
            {
                type = alias;
                continue;
            }

            if (type is LiteralTypeSymbol literal)
            {
                type = literal.UnderlyingType;
                continue;
            }

            return type;
        }
    }

    private static object? CreateParameterTypeDefaultValue(TypeSymbol parameterType)
    {
        if (parameterType.TypeKind == TypeKind.Error)
            return null;

        if (parameterType is LiteralTypeSymbol literalType)
            parameterType = literalType.UnderlyingType;

        if (parameterType is NullableTypeSymbol)
            return null;

        if (!parameterType.IsValueType)
            return null;

        return parameterType.SpecialType switch
        {
            SpecialType.System_Boolean => false,
            SpecialType.System_Char => '\0',
            SpecialType.System_SByte => (sbyte)0,
            SpecialType.System_Byte => (byte)0,
            SpecialType.System_Int16 => (short)0,
            SpecialType.System_UInt16 => (ushort)0,
            SpecialType.System_Int32 => 0,
            SpecialType.System_UInt32 => 0u,
            SpecialType.System_Int64 => 0L,
            SpecialType.System_UInt64 => 0UL,
            SpecialType.System_Single => 0f,
            SpecialType.System_Double => 0d,
            SpecialType.System_Decimal => 0m,
            SpecialType.System_DateTime => default(DateTime),
            _ when parameterType.TypeKind == TypeKind.Enum => 0,
            _ => null
        };
    }

    private static VarianceKind GetDeclaredVariance(TypeParameterSyntax parameter)
    {
        return parameter.VarianceKeyword.Kind switch
        {
            SyntaxKind.OutKeyword => VarianceKind.Out,
            SyntaxKind.InKeyword => VarianceKind.In,
            _ => VarianceKind.None,
        };
    }

    private void ValidateAbstractMemberInNonAbstractType(
        bool isAbstract,
        string memberDisplayName,
        Location location)
    {
        if (!isAbstract)
            return;

        // Interfaces are special (members may be abstract-like by default).
        if (_containingType.TypeKind == TypeKind.Interface)
            return;

        // If you only want to enforce the “class must be abstract” rule:
        if (_containingType.TypeKind == TypeKind.Class && !_containingType.IsAbstract)
        {
            _diagnostics.ReportAbstractMemberInNonAbstractType(
                memberDisplayName,
                _containingType.ToDisplayStringKeywordAware(TypeNameDiagnosticFormat),
                location);
        }

        // Optional stricter rule (C#-like): abstract members not allowed in structs.
        // else if (_containingType.TypeKind == TypeKind.Struct)
        // {
        //     _diagnostics.ReportAbstractMemberNotAllowedInStruct(memberDisplayName, location);
        // }
    }

    private void ReportInstanceMemberInStaticTypeIfNeeded(
        bool isStaticMember,
        string memberName,
        Location location)
    {
        if (!_containingType.IsStatic || isStaticMember)
            return;

        _diagnostics.ReportStaticClassCannotContainInstanceMember(
            _containingType.ToDisplayStringKeywordAware(TypeNameDiagnosticFormat),
            memberName,
            location);
    }

    private void ReportPartialModifierNotSupported(
        SyntaxTokenList modifiers,
        string memberKind,
        string memberName)
    {
        foreach (var modifier in modifiers)
        {
            if (!modifier.IsKind(SyntaxKind.PartialKeyword))
                continue;

            _diagnostics.ReportModifierNotValidOnMember("partial", memberKind, memberName, modifier.GetLocation());
        }
    }

    private void ReportInvalidNamespaceMemberModifiers(
        SyntaxTokenList modifiers,
        string memberKind,
        string memberName,
        bool allowExtern = false)
    {
        foreach (var modifier in modifiers)
        {
            if (modifier.Kind is SyntaxKind.PublicKeyword or SyntaxKind.InternalKeyword or SyntaxKind.FileprivateKeyword ||
                (allowExtern && modifier.IsKind(SyntaxKind.ExternKeyword)))
                continue;

            _diagnostics.ReportModifierNotValidOnMember(modifier.Text, $"top-level {memberKind}", memberName, modifier.GetLocation());
        }
    }

    private static bool HasFileScopeModifier(SyntaxTokenList modifiers)
        => modifiers.Any(static modifier => modifier.Kind == SyntaxKind.FileprivateKeyword);

    private void ValidateInterfaceMemberAccessibility(
        Accessibility accessibility, bool hasBody, bool isStatic, bool isAbstract,
        ref bool isVirtual, bool isSealed, string name, Location location)
    {
        if (_containingType.TypeKind != TypeKind.Interface)
            return;

        if (accessibility == Accessibility.Private)
        {
            if (!hasBody || isAbstract || isVirtual || isSealed)
                _diagnostics.ReportModifierNotValidOnMember("private", "interface member", name, location);
            isVirtual = false;
        }
        else if (!isStatic && hasBody && !isAbstract && !isSealed)
        {
            isVirtual = true;
        }
    }

    private void ValidateInheritanceModifiers(
        ref bool isAbstract,
        ref bool isVirtual,
        ref bool isOverride,
        ref bool isSealed,
        bool isStatic,
        string memberName,
        Location location)
    {
        if (isVirtual && isOverride)
        {
            _diagnostics.ReportInvalidMemberModifierCombination(memberName, "virtual", "override", location);
            isVirtual = false;
        }

        if (isAbstract && isVirtual)
        {
            _diagnostics.ReportInvalidMemberModifierCombination(memberName, "abstract", "virtual", location);
            isVirtual = false;
        }

        if (isAbstract && isSealed)
        {
            _diagnostics.ReportInvalidMemberModifierCombination(memberName, "abstract", "sealed", location);
            isSealed = false;
        }

        if (isAbstract && isStatic && _containingType.TypeKind != TypeKind.Interface)
        {
            _diagnostics.ReportInvalidMemberModifierCombination(memberName, "abstract", "static", location);
            isAbstract = false;
        }
    }

    private int AddExtensionContainerTypeParameters(
        SourceMethodSymbol methodSymbol,
        ImmutableArray<TypeParameterSymbol>.Builder builder)
    {
        if (!IsExtensionContainer || _containingType.TypeParameters.IsDefaultOrEmpty)
            return 0;

        var receiverNamespace = CurrentNamespace!.AsSourceNamespace();
        var ordinal = 0;

        foreach (var tp in _containingType.TypeParameters.OfType<SourceTypeParameterSymbol>())
            builder.Add(CloneTypeParameter(tp, methodSymbol, receiverNamespace, ordinal++));

        return ordinal;
    }

    private void InitializeMethodTypeParameters(
        SourceMethodSymbol methodSymbol,
        TypeParameterListSyntax? typeParameterList,
        SyntaxList<TypeParameterConstraintClauseSyntax> constraintClauses,
        SyntaxTree syntaxTree)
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

        if (hasDeclared)
        {
            TypeParameterInitializer.InitializeMethodTypeParameters(
                methodSymbol,
                _containingType,
                typeParameterList,
                constraintClauses,
                syntaxTree);
        }

        var builder = ImmutableArray.CreateBuilder<TypeParameterSymbol>(
            (hasExtension ? _containingType.TypeParameters.Length : 0) +
            methodSymbol.TypeParameters.Length);

        var ordinal = AddExtensionContainerTypeParameters(methodSymbol, builder);

        if (!methodSymbol.TypeParameters.IsDefaultOrEmpty)
        {
            foreach (var typeParameter in methodSymbol.TypeParameters)
            {
                if (typeParameter is SourceTypeParameterSymbol sourceTypeParameter)
                {
                    builder.Add(CloneTypeParameter(
                        sourceTypeParameter,
                        methodSymbol,
                        CurrentNamespace!.AsSourceNamespace(),
                        ordinal++));
                }
            }
        }

        methodSymbol.SetTypeParameters(builder);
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

        return methodTypeParameters.Length == _containingType.TypeParameters.Length + declaredCount &&
               StartsWithLoweredExtensionTypeParameters(methodTypeParameters);
    }

    private SourceTypeParameterSymbol CloneTypeParameter(
        SourceTypeParameterSymbol sourceTypeParameter,
        SourceMethodSymbol methodSymbol,
        SourceNamespaceSymbol containingNamespace,
        int ordinal)
    {
        var clone = new SourceTypeParameterSymbol(
            sourceTypeParameter.Name,
            methodSymbol,
            _containingType,
            containingNamespace,
            sourceTypeParameter.Locations.ToArray(),
            sourceTypeParameter.DeclaringSyntaxReferences.ToArray(),
            ordinal,
            sourceTypeParameter.ConstraintKind,
            sourceTypeParameter.ConstraintTypeReferences,
            sourceTypeParameter.Variance);

        if (sourceTypeParameter.HasResolvedConstraintTypes)
            clone.SetConstraintTypes(sourceTypeParameter.ConstraintTypes);

        return clone;
    }
}
