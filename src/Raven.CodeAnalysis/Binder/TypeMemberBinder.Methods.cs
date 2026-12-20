using System;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal partial class TypeMemberBinder
{
    public MethodBinder BindMethodDeclaration(MethodDeclarationSyntax methodDecl)
    {
        var explicitInterfaceSpecifier = methodDecl.ExplicitInterfaceSpecifier;
        var identifierToken = ResolveExplicitInterfaceIdentifier(methodDecl.Identifier, explicitInterfaceSpecifier);
        var name = identifierToken.Kind == SyntaxKind.SelfKeyword ? "Invoke" : identifierToken.ValueText;
        var location = identifierToken.GetLocation();
        ReportMemberNameMatchesContainingTypeIfNeeded(name, location);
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
                var interfaceName = interfaceType.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat);
                var interfaceMetadataName = GetInterfaceMetadataName(interfaceType);
                metadataName = $"{interfaceMetadataName}.{name}";
                displayName = $"{interfaceName}.{name}";

                if (!ImplementsInterface(interfaceType))
                {
                    _diagnostics.ReportContainingTypeDoesNotImplementInterface(
                        _containingType.Name,
                        interfaceName,
                        explicitInterfaceSpecifier.Name.GetLocation());
                }
            }
            else
            {
                _diagnostics.ReportExplicitInterfaceSpecifierMustBeInterface(explicitInterfaceSpecifier.Name.GetLocation());
            }
        }

        var hasImplementationBody = methodDecl.Body is not null || methodDecl.ExpressionBody is not null;
        var syntaxParameters = methodDecl.ParameterList.Parameters;
        foreach (var p in syntaxParameters)
        {
            ParameterSyntaxUtilities.ValidatePatternContext(p, hasImplementationBody, _diagnostics);
            ReportParameterModifierByRefTypeConflictIfNeeded(p);

            if (p.BindingKeyword.Kind is SyntaxKind.LetKeyword or SyntaxKind.ValKeyword or SyntaxKind.VarKeyword)
            {
                _diagnostics.ReportParameterBindingKeywordNotAllowed(
                    p.BindingKeyword.Text,
                    p.Identifier.ValueText,
                    p.BindingKeyword.GetLocation());
            }
        }

        var modifiers = methodDecl.Modifiers;
        ReportOpenMemberModifier(modifiers, "method", name);
        ReportRedundantPublicModifierIfNeeded(modifiers);
        var hasStaticModifier = false;
        var isAsync = false;
        var isVirtual = false;
        var hasOverrideModifier = false;
        var isSealed = false;
        var isAbstract = _containingType.TypeKind == TypeKind.Interface && !hasImplementationBody;
        var isExtern = false;
        var isPartial = false;
        var hasNewModifier = false;
        var hasInternalModifier = false;
        foreach (var modifier in modifiers)
        {
            switch (modifier.Kind)
            {
                case SyntaxKind.StaticKeyword: hasStaticModifier = true; break;
                case SyntaxKind.AsyncKeyword: isAsync = true; break;
                case SyntaxKind.VirtualKeyword: isVirtual = true; break;
                case SyntaxKind.OverrideKeyword: hasOverrideModifier = true; break;
                case SyntaxKind.SealedKeyword or SyntaxKind.FinalKeyword: isSealed = true; break;
                case SyntaxKind.AbstractKeyword: isAbstract = true; break;
                case SyntaxKind.ExternKeyword: isExtern = true; break;
                case SyntaxKind.PartialKeyword: isPartial = true; break;
                case SyntaxKind.NewKeyword: hasNewModifier = true; break;
                case SyntaxKind.InternalKeyword: hasInternalModifier = true; break;
            }
        }

        var isStatic = hasStaticModifier;
        var isOverride = hasOverrideModifier;
        var defaultAccessibility = GetDefaultMemberAccessibility();
        var methodAccessibility = AccessibilityUtilities.DetermineAccessibility(modifiers, defaultAccessibility);

        if (isPartial && _containingType is not SourceNamedTypeSymbol { HasPartialModifier: true })
        {
            _diagnostics.ReportPartialMethodRequiresPartialType(
                name,
                location);
        }

        if (isExtensionContainer)
        {
            isStatic = true;
            isVirtual = false;
            isOverride = false;
            isSealed = false;
            isAbstract = false;
            methodAccessibility = hasInternalModifier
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
            location);

        ValidateInheritanceModifiers(
            ref isAbstract,
            ref isVirtual,
            isOverride,
            ref isSealed,
            isStatic,
            displayName,
            location);

        if (isSealed && !isOverride && _containingType.TypeKind != TypeKind.Interface)
        {
            _diagnostics.ReportSealedMemberMustOverride(name, location);
            isSealed = false;
        }

        if (isAbstract && hasImplementationBody)
        {
            _diagnostics.ReportAbstractMemberCannotHaveBody(name, location);
        }

        if (isExtern && !isStatic)
        {
            _diagnostics.ReportExternMemberMustBeStatic(name, location);
            isStatic = true;
        }

        if (isExtern && hasImplementationBody)
        {
            _diagnostics.ReportExternMemberCannotHaveBody(name, location);
        }

        ValidateAbstractMemberInNonAbstractType(isAbstract, displayName, location);

        if (isStatic && (isVirtual || isOverride))
        {
            if (isVirtual)
                _diagnostics.ReportStaticMemberCannotBeVirtualOrOverride(name, "virtual", location);
            if (isOverride)
                _diagnostics.ReportStaticMemberCannotBeVirtualOrOverride(name, "override", location);

            isVirtual = false;
            isOverride = false;
            isSealed = false;
            isAbstract = false;
        }

        if (isVirtual && !isOverride && _containingType.IsClosed && _containingType.TypeKind != TypeKind.Interface)
        {
            _diagnostics.ReportVirtualMemberInClosedType(name, _containingType.Name, location);
            isVirtual = false;
        }

        if (isPartial)
        {
            if (isExtensionContainer)
                _diagnostics.ReportModifierNotValidOnMember("partial", "extension method", name, location);

            if (explicitInterfaceType is not null)
                _diagnostics.ReportModifierNotValidOnMember("partial", "explicit interface method", name, location);

            if (_containingType.TypeKind == TypeKind.Interface)
                _diagnostics.ReportModifierNotValidOnMember("partial", "interface method", name, location);

            if (isAbstract)
                _diagnostics.ReportModifierNotValidOnMember("partial", "abstract method", name, location);

            if (isVirtual || isOverride || isSealed || isExtern || isAsync)
                _diagnostics.ReportModifierNotValidOnMember("partial", "method", name, location);
        }

        if (explicitInterfaceType is null)
            ValidateInterfaceMemberAccessibility(methodAccessibility,
                hasImplementationBody,
                isStatic, isAbstract, ref isVirtual, isSealed, name, location);

        MethodSymbol? overriddenMethod = null;

        var methodKind = explicitInterfaceType is not null ? MethodKind.ExplicitInterfaceImplementation : MethodKind.Ordinary;

        var defaultReturnType = isAsync
            ? Compilation.GetSpecialType(SpecialType.System_Threading_Tasks_Task)
            : Compilation.GetSpecialType(SpecialType.System_Unit);

        SourceMethodSymbol CreateMethod() => new SourceMethodSymbol(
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
            declaredAccessibility: methodAccessibility);

        var methodSymbol = SemanticModel.GetOrCreateMethodSymbolForBinding(
            methodDecl, () => FindReusableMethodSignatureSkeleton(metadataName, methodDecl) ?? CreateMethod());
        // A definition can be revisited after merging. Bind its local names and diagnostics
        // independently without replacing the implementation signature used by the body.
        if (isPartial && !hasImplementationBody && methodSymbol.HasPartialImplementation)
            methodSymbol = CreateMethod();

        var hadPriorPartialSignature = methodSymbol.IsPartialMember;
        var priorPartialScopedKinds = hadPriorPartialSignature
            ? methodSymbol.Parameters.Select(static parameter => parameter.ScopedKind).ToImmutableArray()
            : ImmutableArray<ScopedKind>.Empty;
        var isExtensionMember = isExtensionContainer && !hasStaticModifier;

        if (isExtensionMember)
            methodSymbol.MarkDeclaredInExtension();

        InitializeMethodTypeParameters(methodSymbol, methodDecl.TypeParameterList, methodDecl.ConstraintClauses, methodDecl.SyntaxTree);

        var hasInvalidAsyncReturnType = false;

        var methodBinder = new MethodBinder(methodSymbol, this);
        methodBinder.EnsureTypeParameterConstraintTypesResolved(methodSymbol.TypeParameters);

        var kindDisplay = GetMethodKindDisplay(methodKind);
        var memberName = GetMemberDisplayName(displayName);
        var declaredMethodTypeParameterCount = methodDecl.TypeParameterList?.Parameters.Count ?? 0;
        ValidateTypeParameterConstraintAccessibility(
            methodSymbol.TypeParameters.Skip(methodSymbol.TypeParameters.Length - declaredMethodTypeParameterCount),
            methodAccessibility,
            _containingType,
            kindDisplay,
            memberName,
            _diagnostics);

        var signatureTypeResolutionOptions = CreateMemberSignatureTypeResolutionOptions(methodSymbol.TypeParameters);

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

        // Reserve the first slot for an extension receiver. Resolve it after the declared
        // parameters to preserve diagnostic order without inserting into a temporary list.
        var offset = isExtensionMember && _extensionReceiverTypeSyntax is not null ? 1 : 0;
        var signatureArray = new (TypeSymbol type, RefKind refKind)[syntaxParameters.Count + offset];
        var details = new (string name, bool variadic)[syntaxParameters.Count];
        for (var i = 0; i < syntaxParameters.Count; i++)
        {
            var syntax = syntaxParameters[i];
            var paramName = ParameterSyntaxUtilities.GetParameterName(syntax, i);
            var refKind = ParameterSyntaxUtilities.GetRefKind(syntax);
            var typeSyntax = ParameterSyntaxUtilities.GetDeclaredTypeSyntax(syntax);
            var declared = typeSyntax is null
                ? Compilation.ErrorTypeSymbol
                : ResolveParameterTypeSyntaxForSignature(methodBinder, typeSyntax, refKind, signatureTypeResolutionOptions);
            var type = VariadicParameters.Normalize(Compilation, syntax, declared, paramName, _diagnostics, out var variadic);
            signatureArray[i + offset] = (type, refKind);
            details[i] = (paramName, variadic);
        }

        TypeSymbol? receiverType = null;
        if (isExtensionMember && _extensionReceiverTypeSyntax is not null)
        {
            receiverType = ResolveTypeSyntaxForSignature(methodBinder, _extensionReceiverTypeSyntax, RefKind.None, signatureTypeResolutionOptions);
            signatureArray[0] = (receiverType, RefKind.None);
        }

        ValidateTypeAccessibility(
            returnType,
            methodAccessibility,
            kindDisplay,
            memberName,
            "return",
            methodDecl.ReturnType?.Type.GetLocation() ?? methodDecl.Identifier.GetLocation());

        if (receiverType is not null && _extensionReceiverTypeSyntax is not null)
        {
            ValidateTypeAccessibility(
                receiverType,
                methodAccessibility,
                kindDisplay,
                memberName,
                "receiver",
                _extensionReceiverTypeSyntax.GetLocation());
        }

        for (var i = 0; i < syntaxParameters.Count; i++)
        {
            var syntax = syntaxParameters[i];
            ValidateTypeAccessibility(signatureArray[i + offset].type, methodAccessibility, kindDisplay, memberName,
                $"parameter '{details[i].name}'", syntax.TypeAnnotation?.Type.GetLocation() ?? syntax.GetLocation());
        }

        if (explicitInterfaceType is not null)
        {
            explicitInterfaceMember = FindExplicitInterfaceImplementation(
                explicitInterfaceType,
                name,
                returnType,
                signatureArray,
                methodSymbol.TypeArguments);

            if (explicitInterfaceMember is null)
            {
                _diagnostics.ReportExplicitInterfaceMemberNotFound(
                    explicitInterfaceType.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat),
                    name,
                    location);
            }
        }

        if (explicitInterfaceType is null && isOverride)
        {
            var candidate = FindInheritedMethod(SemanticModel, _containingType, name, isStatic,
                signatureArray, methodSymbol.TypeParameters, overrideReturnType: returnType);

            if (candidate is not { IsVirtual: true })
            {
                _diagnostics.ReportOverrideMemberNotFound(methodSymbol.ToDisplayString(), "method", location);
                isOverride = false;
                isVirtual = false;
                isSealed = false;
            }
            else if (candidate is { IsFinal: true } sealedMethod)
            {
                _diagnostics.ReportCannotOverrideSealedMember(name, sealedMethod.Name, location);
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
            var hiddenMember = FindInheritedMethod(SemanticModel, _containingType, name, isStatic,
                signatureArray, methodSymbol.TypeParameters, overrideReturnType: null);
            ReportMemberHidingIfNeeded(hiddenMember, name, hasNewModifier, location);
        }

        if (overriddenMethod is not null)
            methodSymbol.SetOverriddenMethod(overriddenMethod);

        if (explicitInterfaceMember is not null)
            methodSymbol.SetExplicitInterfaceImplementations(ImmutableArray.Create(explicitInterfaceMember));

        var argumentsBinding = functionOperand is null ? null : methodDecl.ArgumentsBinding;
        var parameters = ImmutableArray.CreateBuilder<SourceParameterSymbol>(signatureArray.Length + (argumentsBinding is null ? 0 : 1));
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

        for (var i = 0; i < syntaxParameters.Count; i++)
        {
            var syntax = syntaxParameters[i];
            var (paramName, isVarParams) = details[i];
            var (paramType, refKind) = signatureArray[i + offset];
            var defaultResult = ParameterDefaults.Process(
                syntax,
                paramType,
                paramName,
                _diagnostics,
                ref seenOptionalParameter, context: this);
            var pSymbol = new SourceParameterSymbol(
                paramName,
                paramType,
                methodSymbol,
                _containingType,
                CurrentNamespace!.AsSourceNamespace(),
                [syntax.Pattern?.GetLocation() ?? syntax.Identifier.GetLocation()],
                [syntax.GetReference()],
                refKind,
                defaultResult.HasExplicitDefaultValue,
                defaultResult.ExplicitDefaultValue,
                refKind is RefKind.Ref or RefKind.Out,
                isVarParams,
                ParameterSyntaxUtilities.GetScopedKind(syntax, paramType, _diagnostics),
                hasImplicitName: syntax.Pattern is not null
            );
            parameters.Add(pSymbol);
        }

        if (argumentsBinding is not null)
        {
            var nullableObject = new NullableTypeSymbol(Compilation.GetSpecialType(SpecialType.System_Object),
                null, null, null, []);
            parameters.Add(new SourceParameterSymbol(argumentsBinding.Identifier.ValueText,
                Compilation.CreateArrayTypeSymbol(nullableObject), methodSymbol, _containingType, CurrentNamespace,
                [argumentsBinding.Identifier.GetLocation()], [argumentsBinding.GetReference()]));
        }

        methodSymbol.SetReturnType(returnType);
        methodSymbol.SetParameters(parameters.MoveToImmutable());
        if (overriddenMethod is not null)
            RefSafetyContractAnalyzer.ReportWeakenedParameterContracts(
                overriddenMethod,
                methodSymbol,
                syntaxParameters,
                _diagnostics);
        if (explicitInterfaceMember is not null)
            RefSafetyContractAnalyzer.ReportWeakenedParameterContracts(
                explicitInterfaceMember,
                methodSymbol,
                syntaxParameters,
                _diagnostics);
        methodSymbol.MarkSignatureBindingComplete();
        RemoveStaleMethodSignatureSkeletons(metadataName, methodDecl, methodSymbol);

        if (isPartial)
        {
            if (hadPriorPartialSignature)
            {
                RefSafetyContractAnalyzer.ReportMismatchedPartialParameters(
                    priorPartialScopedKinds,
                    methodSymbol,
                    syntaxParameters,
                    _diagnostics);
            }

            if (MergePartialMethodDeclaration(methodDecl, methodSymbol, signatureArray, hasImplementationBody) is { } merged)
            {
                if (ReferenceEquals(merged, methodSymbol))
                    return methodBinder;

                var mergedBinder = new MethodBinder(merged, this);
                mergedBinder.EnsureTypeParameterConstraintTypesResolved(merged.TypeParameters);
                return mergedBinder;
            }
        }

        CheckForDuplicateSignature(metadataName, displayName, signatureArray, location, methodDecl, methodSymbol.TypeArguments);

        if (hasInvalidAsyncReturnType)
            methodSymbol.MarkAsyncReturnTypeError();
        return methodBinder;
    }
}
