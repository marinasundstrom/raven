using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal partial class TypeMemberBinder
{
    private BlockBinder CreateMemberInitializerBinder(SyntaxNode initializer, bool isStatic)
    {
        SourceMethodSymbol? primary = null;
        if (!isStatic && _containingType is SourceNamedTypeSymbol source)
        {
            foreach (var member in source.GetMembers(".ctor"))
            {
                if (member is SourceMethodSymbol { IsPrimaryConstructorSymbol: true } method)
                {
                    primary = method;
                    break;
                }
            }
        }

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
        // The field grammar permits a single declarator.
        if (declaration.Declarators.Count == 0)
            return;

        var decl = declaration.Declarators[0];
        var identifier = decl.Identifier;
        var name = identifier.ValueText;
        var location = identifier.GetLocation();
        var isConstDeclaration = declarationKeyword.Kind == SyntaxKind.ConstKeyword;
        ReportPartialModifierNotSupported(modifiers, "field", name);
        if (IsNamespaceMembersContainer)
            ReportInvalidNamespaceMemberModifiers(
                modifiers,
                "const",
                name,
                allowExtern: isConstDeclaration);
        else
            ReportRedundantPublicModifierIfNeeded(modifiers);

        var isExternalConstant = isConstDeclaration && modifiers.Any(static m => m.Kind == SyntaxKind.ExternKeyword);
        var isReadonlyField = modifiers.Any(static m => m.Kind == SyntaxKind.ReadonlyKeyword);
        var isStatic = isConstDeclaration || modifiers.Any(static m => m.Kind == SyntaxKind.StaticKeyword);
        if (_containingType is SourceNamedTypeSymbol { IsReadOnly: true } and not SourceUnionSymbol &&
            !isStatic &&
            !isReadonlyField)
        {
            _diagnostics.ReportReadonlyStructMemberMustBeReadonly(
                name,
                declaration.GetLocation());
        }
        var hasNewModifier = modifiers.Any(static m => m.Kind == SyntaxKind.NewKeyword);
        var isRequired = modifiers.Any(static m => m.IsKind(SyntaxKind.RequiredKeyword));
        var fieldAccessibility = AccessibilityUtilities.DetermineAccessibility(
            modifiers,
            GetDefaultMemberAccessibility());

        ReportMemberNameMatchesContainingTypeIfNeeded(name, location);

        TypeSymbol? fieldType = null;
        if (decl.TypeAnnotation is { } annotation)
        {
            var declared = ResolveTypeSyntaxForSignature(this, annotation.Type, RefKind.None);
            fieldType = EnsureTypeValidForField(declared, annotation.Type.GetLocation());
        }

        BoundExpression? initializer = null;
        object? constantValue = null;
        var constantValueComputed = false;

        if (isExternalConstant && decl.TypeAnnotation is null)
            _diagnostics.ReportExternalConstantRequiresType(name, location);

        if (decl.Initializer is { Value: var expression })
        {
            var exprBinder = CreateMemberInitializerBinder(expression, isStatic);
            var bound = fieldType is null
                ? exprBinder.BindExpression(expression)
                : exprBinder.BindExpressionWithTargetTypeForSemanticQuery(expression, fieldType);

            foreach (var diag in exprBinder.Diagnostics.AsEnumerable())
                _diagnostics.Report(diag);

            if (decl.TypeAnnotation is null && bound.Type is { } inferred)
                fieldType = TypeSymbolNormalization.NormalizeForInference(inferred);

            fieldType ??= BindingRuntime.GetSpecialType(SpecialType.System_Object);

            initializer = isConstDeclaration ? bound : ConvertMemberInitializer(bound, fieldType, expression);
            if (isConstDeclaration && bound is not BoundErrorExpression)
            {
                if (!exprBinder.TryEvaluateConstant(bound, expression, out var evaluated))
                {
                    _diagnostics.ReportConstFieldMustBeConstant(name, expression.GetLocation());
                }
                else if (!ConstantValueEvaluator.TryConvert(fieldType, evaluated, out constantValue))
                {
                    var display = fieldType.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat);
                    _diagnostics.ReportConstFieldCannotConvert(name, display, expression.GetLocation());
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
                _diagnostics.ReportConstFieldRequiresInitializer(name, location);
        }

        fieldType ??= BindingRuntime.GetSpecialType(SpecialType.System_Object);

        if (isExternalConstant)
        {
            if (Compilation.Options.ExternalConstantValues.TryGetValue(name, out var externalValue))
            {
                if (ConstantValueEvaluator.TryParseExternal(fieldType, externalValue, out var parsedValue))
                {
                    constantValue = parsedValue;
                    constantValueComputed = true;
                    initializer = null;

                    if (decl.Initializer is not null)
                    {
                        _diagnostics.ReportExternalConstantInitializerOverridden(name, location);
                    }
                }
                else
                {
                    var display = fieldType.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat);
                    _diagnostics.ReportExternalConstantCannotConvert(
                        externalValue,
                        display,
                        name,
                        location);
                }
            }
            else if (decl.Initializer is null)
            {
                _diagnostics.ReportExternalConstantRequiresValue(name, location);
            }
        }

        if (fieldType is RefTypeSymbol refType)
        {
            if (!_containingType.IsRefLikeType)
            {
                _diagnostics.ReportRefFieldRequiresRefStruct(name, location);
            }

            if (isStatic)
            {
                _diagnostics.ReportRefFieldCannotBeStatic(name, location);
            }

            if (SemanticFacts.MayBeRefLike(refType.ElementType))
            {
                _diagnostics.ReportRefFieldCannotReferToRefLikeType(
                    name,
                    refType.ElementType.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat),
                    location);
            }
        }

        var isMutable = !isConstDeclaration && !isReadonlyField;

        // Required fields must be mutable (assignable from an object initializer or equivalent init semantics).
        if (isRequired && !isMutable)
        {
            _diagnostics.ReportRequiredFieldMustBeMutable(name, location);
        }

        var fieldTypeLocation = decl.TypeAnnotation?.Type.GetLocation() ?? location;
        ValidateTypeAccessibility(
            fieldType,
            fieldAccessibility,
            "field",
            GetMemberDisplayName(name),
            $"field '{name}'",
            fieldTypeLocation);

        ReportInstanceMemberInStaticTypeIfNeeded(
            isStatic,
            name,
            location);

        if (!IsExtensionContainer)
        {
            var hiddenMember = FindHidingFieldCandidate(name, isStatic, fieldType);
            ReportMemberHidingIfNeeded(hiddenMember, name, hasNewModifier, location);
        }

        // Full binding may revisit a field after later member signatures become
        // available. Keep its canonical symbol and complete its initializer;
        // constructing a duplicate would leave earlier bound references stale.
        foreach (var member in _containingType.GetMembers(name))
        {
            if (member is not SourceFieldSymbol existing ||
                !SymbolDeclarationUtilities.HasDeclaringSpan(existing, decl) ||
                (!isConstDeclaration && !SymbolEqualityComparer.Default.Equals(existing.Type, fieldType)))
                continue;

            if (constantValueComputed)
                existing.CompleteConstant(fieldType, constantValue);
            else if (!isConstDeclaration)
                existing.SetInitializer(initializer);

            return;
        }

        var symbol = new SourceFieldSymbol(
            name,
            fieldType,
            isStatic: isStatic,
            isMutable: isMutable,
            isConst: constantValueComputed,
            constantValue: constantValueComputed ? constantValue : null,
            _containingType,
            _containingType,
            CurrentNamespace!.AsSourceNamespace(),
            [decl.GetLocation()],
            [decl.GetReference(), declarationReference],
            initializer,
            declaredAccessibility: fieldAccessibility
        );

        if (IsNamespaceMembersContainer && HasFileScopeModifier(modifiers))
            symbol.MarkFileScoped(decl.SyntaxTree?.FilePath);

        if (isRequired)
            symbol.MarkAsRequired();
    }

    private BoundExpression ConvertMemberInitializer(BoundExpression initializer, TypeSymbol targetType, ExpressionSyntax syntax)
    {
        if (initializer is BoundErrorExpression || targetType.TypeKind == TypeKind.Error ||
            initializer.Type is not { } sourceType || sourceType.ContainsErrorType())
            return initializer;

        var conversion = BindingRuntime.ClassifyConversion(sourceType, targetType, true);
        if (!conversion.Exists || !conversion.IsImplicit)
        {
            ReportCannotAssignFromTypeToType(sourceType, targetType, syntax.GetLocation());
            return new BoundErrorExpression(targetType, null, BoundExpressionReason.TypeMismatch);
        }

        return conversion.IsIdentity ? initializer : BoundFactory.CreateConversionExpression(initializer, targetType, conversion);
    }

    private FieldSymbol? FindHidingFieldCandidate(string name, bool isStatic, TypeSymbol fieldType)
    {
        var newType = StripNullableReference(fieldType);
        for (var baseType = _containingType.BaseType; baseType is not null; baseType = baseType.BaseType)
        {
            foreach (var member in baseType.GetMembers(name))
            {
                if (member is not FieldSymbol field || field.IsStatic != isStatic || !AccessibilityUtilities.IsAccessible(field, _containingType))
                    continue;

                var existingType = StripNullableReference(field.Type);

                if (!SymbolEqualityComparer.Default.Equals(existingType, newType))
                    continue;

                return field;
            }
        }

        return null;
    }
}
