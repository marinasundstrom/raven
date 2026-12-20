using System;
using System.Collections.Generic;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal sealed class FunctionBinder(Binder parent, FunctionStatementSyntax syntax)
    : Binder(CreateParentBinder(parent, syntax))
{
    private readonly FunctionStatementSyntax _syntax = syntax;
    private MethodBinder? _methodBodyBinder;
    private SourceMethodSymbol? _methodSymbol;

    public override Symbol? BindDeclaredSymbol(SyntaxNode node)
        => node == _syntax ? GetMethodSymbol() : base.BindDeclaredSymbol(node);

    public MethodSymbol GetMethodSymbol()
    {
        if (_methodSymbol is not null)
        {
            ValidateNamespaceFunctionAccessibility(_methodSymbol);
            return _methodSymbol;
        }

        var compilation = Compilation;
        if (compilation.TryGetMethodSymbol(_syntax, out var cachedMethod) &&
            cachedMethod is SourceMethodSymbol { IsSignatureSkeleton: false } cachedCompletedMethod)
        {
            _methodSymbol = cachedCompletedMethod;
            _methodBodyBinder ??= new MethodBinder(_methodSymbol, this);
            ValidateNamespaceFunctionAccessibility(_methodSymbol);
            return _methodSymbol;
        }

        var container = ResolveContainingType();
        if (container is null)
            throw new InvalidOperationException("Unable to resolve containing type for function declaration.");

        var name = _syntax.Identifier.ValueText;
        var existingMethod = FindDeclaredMethod(container, name);
        if (existingMethod is { IsSignatureSkeleton: false } existingSource)
        {
            _methodSymbol = existingSource;
            compilation.RegisterMethodSymbol(_syntax, _methodSymbol);
            ValidateNamespaceFunctionAccessibility(_methodSymbol);
            return _methodSymbol;
        }

        var isNamespaceMember = IsNamespaceLevelFunctionMember(_syntax);
        var modifiers = _syntax.Modifiers;
        var isAsync = false;
        var isExtern = false;
        var isFilePrivate = false;
        for (var i = 0; i < modifiers.Count; i++)
        {
            var kind = modifiers[i].Kind;
            isAsync |= kind == SyntaxKind.AsyncKeyword;
            isExtern |= kind == SyntaxKind.ExternKeyword;
            isFilePrivate |= kind == SyntaxKind.FileprivateKeyword;
        }

        var inferredReturnType = isAsync
            ? compilation.GetSpecialType(SpecialType.System_Threading_Tasks_Task)
            : compilation.GetSpecialType(SpecialType.System_Unit);

        var isSubmissionFunction = compilation.IsSubmission && _syntax.Parent is GlobalStatementSyntax;
        var accessibility = isSubmissionFunction
            ? AccessibilityUtilities.DetermineAccessibility(modifiers, Accessibility.Public)
            : isNamespaceMember
                ? AccessibilityUtilities.DetermineAccessibility(modifiers, Accessibility.Internal)
                : Accessibility.Internal;

        _methodSymbol = existingMethod ?? new SourceMethodSymbol(
                name,
                inferredReturnType,
                [],
                container,
                container,
                container.ContainingNamespace,
                [_syntax.GetLocation()],
                [_syntax.GetReference()],
                isStatic: true,
                isAsync: isAsync,
                isExtern: isExtern,
                declaredAccessibility: accessibility);

        TypeParameterInitializer.InitializeMethodTypeParameters(
            _methodSymbol,
            container,
            _syntax.TypeParameterList,
            _syntax.ConstraintClauses,
            _syntax.SyntaxTree,
            _diagnostics);

        _methodBodyBinder ??= new MethodBinder(_methodSymbol, this);
        var methodBinder = _methodBodyBinder;

        if (_methodSymbol.TypeParameters.Length > 0)
            methodBinder.EnsureTypeParameterConstraintTypesResolved(_methodSymbol.TypeParameters);

        var hasInvalidAsyncReturnType = false;

        var returnType = _syntax.ReturnType is null
            ? inferredReturnType
            : methodBinder.BindTypeSyntaxAndReport(_syntax.ReturnType.Type);

        if (isAsync && _syntax.ReturnType is { } annotatedReturn &&
            (!IsValidAsyncReturnType(returnType) || returnType.TypeKind == TypeKind.Error))
        {
            var display = returnType.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat);
            var suggestedReturnType = AsyncReturnTypeUtilities.GetSuggestedAsyncReturnTypeDisplay(compilation, returnType);
            _diagnostics.ReportAsyncReturnTypeMustBeTaskLike(display, suggestedReturnType, annotatedReturn.Type.GetLocation());
            returnType = compilation.GetSpecialType(SpecialType.System_Threading_Tasks_Task);
            hasInvalidAsyncReturnType = true;
        }

        _methodSymbol.SetReturnType(returnType);

        if (hasInvalidAsyncReturnType)
            _methodSymbol.MarkAsyncReturnTypeError();

        var hasBody = _syntax.Body is not null || _syntax.ExpressionBody is not null;
        if (isExtern && hasBody)
        {
            _diagnostics.ReportExternMemberCannotHaveBody(name, _syntax.Identifier.GetLocation());
        }

        var syntaxParameters = _syntax.ParameterList.Parameters;
        var parameters = new List<SourceParameterSymbol>(syntaxParameters.Count);
        var seenOptionalParameter = false;
        foreach (var p in syntaxParameters)
        {
            var parameterName = p.Identifier.ValueText;
            ParameterSyntaxUtilities.ValidatePatternContext(p, hasBody, _diagnostics);
            var typeSyntax = ParameterSyntaxUtilities.GetDeclaredTypeSyntax(p);
            if (typeSyntax is ByRefTypeSyntax &&
                p.RefKindKeyword.Kind is SyntaxKind.RefKeyword or SyntaxKind.OutKeyword or SyntaxKind.InKeyword)
            {
                _diagnostics.ReportParameterModifierCannotBeCombinedWithByRefType(
                    parameterName,
                    p.RefKindKeyword.Text,
                    typeSyntax.GetLocation());
            }

            var refKind = ParameterSyntaxUtilities.GetRefKind(p);

            TypeSymbol type;
            if (typeSyntax is null)
            {
                _diagnostics.ReportParameterTypeAnnotationRequired(
                    parameterName,
                    p.Identifier.GetLocation());
                type = compilation.ErrorTypeSymbol;
            }
            else
            {
                var boundTypeSyntax = refKind.IsByRef && typeSyntax is ByRefTypeSyntax byRefType
                    ? byRefType.ElementType
                    : typeSyntax;
                type = methodBinder.BindTypeSyntaxAndReport(boundTypeSyntax);
                type = methodBinder.EnsureTypeValidForStorageLocation(type, boundTypeSyntax.GetLocation());
            }

            if (p.BindingKeyword.Kind is SyntaxKind.LetKeyword or SyntaxKind.ValKeyword or SyntaxKind.VarKeyword)
            {
                _diagnostics.ReportParameterBindingKeywordNotAllowed(
                    p.BindingKeyword.Text,
                    parameterName,
                    p.BindingKeyword.GetLocation());
            }

            var isMutable = refKind is RefKind.Ref or RefKind.Out;

            var defaultResult = ParameterDefaults.Process(
                p,
                type,
                parameterName,
                _diagnostics,
                ref seenOptionalParameter, context: this);

            type = VariadicParameters.Normalize(
                compilation,
                p,
                type,
                parameterName,
                _diagnostics,
                out var isVarParams);

            parameters.Add(new SourceParameterSymbol(
                ParameterSyntaxUtilities.GetParameterName(p, parameters.Count),
                type,
                _methodSymbol,
                container,
                container.ContainingNamespace,
                [p.Pattern?.GetLocation() ?? p.Identifier.GetLocation()],
                [p.GetReference()],
                refKind,
                defaultResult.HasExplicitDefaultValue,
                defaultResult.ExplicitDefaultValue,
                isMutable,
                isVarParams,
                ParameterSyntaxUtilities.GetScopedKind(p, type, _diagnostics),
                hasImplicitName: p.Pattern is not null));
        }

        _methodSymbol.SetParameters(parameters);

        ValidateNamespaceFunctionAccessibility(_methodSymbol);

        _methodSymbol.MarkSignatureBindingComplete();
        compilation.RegisterMethodSymbol(_syntax, _methodSymbol);

        if (isNamespaceMember && isFilePrivate)
            _methodSymbol.MarkFileScoped(_syntax.SyntaxTree?.FilePath);

        return _methodSymbol;
    }

    private SourceMethodSymbol? FindDeclaredMethod(NamedTypeSymbol container, string name)
    {
        foreach (var member in container.GetMembers(name))
        {
            if (member is not SourceMethodSymbol method)
                continue;

            foreach (var reference in method.DeclaringSyntaxReferences)
            {
                if (reference.GetSyntax() == _syntax)
                    return method;
            }
        }

        return null;
    }

    private void ValidateNamespaceFunctionAccessibility(SourceMethodSymbol method)
    {
        if (!IsNamespaceLevelFunctionMember(_syntax) || method.IsSignatureSkeleton)
            return;

        EnsureTypeParameterConstraintTypesResolved(method.TypeParameters);
        TypeMemberBinder.ValidateTypeParameterConstraintAccessibility(
            method.TypeParameters,
            method.DeclaredAccessibility,
            containingType: null,
            "function",
            method.Name,
            _diagnostics);

        TypeMemberBinder.ValidateTypeAccessibility(
            method.ReturnType,
            method.DeclaredAccessibility,
            containingType: null,
            "function",
            method.Name,
            "return",
            _diagnostics,
            _syntax.ReturnType?.Type.GetLocation() ?? _syntax.Identifier.GetLocation());

        // Match signature construction, which enumerates parameter nodes and
        // ignores recovery tokens that need not occupy separator slots.
        var parameters = method.Parameters;
        var index = 0;
        foreach (var parameterSyntax in _syntax.ParameterList.Parameters)
        {
            if (index >= parameters.Length)
                break;
            var parameter = parameters[index++];
            TypeMemberBinder.ValidateTypeAccessibility(
                parameter.Type,
                method.DeclaredAccessibility,
                containingType: null,
                "function",
                method.Name,
                $"parameter '{parameter.Name}'",
                _diagnostics,
                parameterSyntax.TypeAnnotation?.Type.GetLocation() ?? parameterSyntax.Identifier.GetLocation());
        }
    }

    private NamedTypeSymbol? ResolveContainingType()
    {
        if (TryResolveNamespaceMembersContainer() is { } namespaceMembersContainer)
            return namespaceMembersContainer;

        // Local functions should bind within the enclosing type context, not
        // require a synthesized Program type.
        for (var current = ParentBinder; current is not null; current = current.ParentBinder)
        {
            switch (current.ContainingSymbol)
            {
                case NamedTypeSymbol namedType:
                    return namedType;
                case MethodSymbol method when method.ContainingType is not null:
                    return method.ContainingType;
            }
        }

        if (TryResolveTopLevelProgramContainer() is { } topLevelContainer)
            return topLevelContainer;

        return Compilation.SourceGlobalNamespace.LookupType("Program") as NamedTypeSymbol;
    }

    private NamedTypeSymbol? TryResolveNamespaceMembersContainer()
    {
        if (!IsNamespaceLevelFunctionMember(_syntax))
            return null;

        var targetNamespace = ResolveNamespaceMemberNamespace(_syntax);
        return targetNamespace is null
            ? null
            : Compilation.GetOrCreateNamespaceMembersContainer(targetNamespace, _syntax);
    }

    private NamedTypeSymbol? TryResolveTopLevelProgramContainer()
    {
        if (_syntax.SyntaxTree?.GetRoot() is not CompilationUnitSyntax compilationUnit)
            return null;

        var bindableGlobals = Compilation.GetBindableGlobalStatements(compilationUnit);
        if (bindableGlobals.Count == 0)
            return null;

        var fileScopedNamespace = compilationUnit.Members
            .OfType<FileScopedNamespaceDeclarationSyntax>()
            .FirstOrDefault();

        var targetNamespace = fileScopedNamespace is null
            ? Compilation.SourceGlobalNamespace
            : Compilation.GetOrCreateNamespaceSymbol(fileScopedNamespace.Name.ToValueString())?.AsSourceNamespace()
                ?? Compilation.SourceGlobalNamespace;

        var (programClass, _, _) = Compilation.GetOrCreateTopLevelProgram(
            compilationUnit,
            targetNamespace,
            bindableGlobals);

        return programClass;
    }

    private SourceNamespaceSymbol? ResolveNamespaceMemberNamespace(SyntaxNode syntax)
    {
        if (syntax.Parent is not GlobalStatementSyntax)
            return null;

        var namespaceName = string.Join(
            ".",
            syntax.Ancestors()
                .OfType<BaseNamespaceDeclarationSyntax>()
                .Reverse()
                .Select(static declaration => declaration.Name.ToValueString()));

        return string.IsNullOrEmpty(namespaceName)
            ? Compilation.SourceGlobalNamespace
            : Compilation.GetOrCreateNamespaceSymbol(namespaceName)?.AsSourceNamespace();
    }

    private bool IsNamespaceLevelFunctionMember(FunctionStatementSyntax syntax)
        => syntax.Parent is GlobalStatementSyntax globalStatement &&
            Compilation.IsTopLevelFunctionMember(globalStatement) &&
            !Compilation.IsFileScopeLocalFunction(globalStatement);

    private static Binder CreateParentBinder(Binder parent, FunctionStatementSyntax syntax)
    {
        if (!parent.Compilation.IsSubmission ||
            syntax.Parent is not GlobalStatementSyntax globalStatement ||
            !Compilation.IsTopLevelFunctionMember(globalStatement))
        {
            return parent;
        }

        for (var current = parent; current is not null; current = current.ParentBinder)
        {
            if (current is SubmissionBinder)
                return parent;
        }

        return new SubmissionBinder(parent, parent.Compilation);
    }

    public MethodBinder GetMethodBodyBinder()
    {
        if (_methodBodyBinder is not null)
            return _methodBodyBinder;

        var methodSymbol = Compilation.TryGetMethodSymbol(_syntax, out var cachedMethod) &&
            cachedMethod is SourceMethodSymbol { IsSignatureSkeleton: false }
                ? cachedMethod
                : GetMethodSymbol();
        return _methodBodyBinder ??= new MethodBinder(methodSymbol!, this);
    }
}
