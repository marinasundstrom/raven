using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal partial class TypeMemberBinder
{
    public MethodBinder BindOperatorDeclaration(OperatorDeclarationSyntax operatorDecl)
    {
        var token = operatorDecl.OperatorToken;
        var text = OperatorFacts.GetDisplayText(token.Kind);
        var count = operatorDecl.ParameterList.Parameters.Count;
        var compound = OperatorFacts.GetCompoundAssignmentMetadataName(token.Kind) is not null ||
            (count == 0 && OperatorFacts.GetInstanceIncrementMetadataName(token.Kind) is not null);
        ValidateOperatorModifiers(operatorDecl, text, operatorDecl.FuncKeyword, compound);

        var valid = OperatorFacts.TryGetUserDefinedOperatorInfo(operatorDecl, out var info);
        if (!valid)
        {
            _diagnostics.ReportOperatorParameterCountInvalid(text, OperatorFacts.GetExpectedParameterCountDescription(token.Kind),
                operatorDecl.ParameterList.GetLocation());
        }

        if (token.Kind is SyntaxKind.AmpersandAmpersandToken or SyntaxKind.BarBarToken or SyntaxKind.AndToken or SyntaxKind.OrToken)
            _diagnostics.ReportLogicalOperatorRequiresTruthOperators(text, token.GetLocation());

        var isAbstract = _containingType.TypeKind == TypeKind.Interface && operatorDecl.Body is null && operatorDecl.ExpressionBody is null;
        return BindOperatorSignature(operatorDecl, token, operatorDecl.ReturnType, valid ? info.MetadataName : text, text,
            MethodKind.UserDefinedOperator, compound, isAbstract);
    }

    public MethodBinder BindConversionOperatorDeclaration(ConversionOperatorDeclarationSyntax conversionDecl)
    {
        var token = conversionDecl.ConversionKindKeyword;
        var text = OperatorFacts.GetConversionOperatorDisplayText(token.Kind);
        ValidateOperatorModifiers(conversionDecl, text, token, compound: false);
        if (conversionDecl.ParameterList.Parameters.Count != 1)
            _diagnostics.ReportOperatorParameterCountInvalid(text, "1", conversionDecl.ParameterList.GetLocation());

        var name = OperatorFacts.TryGetConversionOperatorMetadataName(conversionDecl, out var metadataName) ? metadataName : text;
        return BindOperatorSignature(conversionDecl, token, conversionDecl.ReturnType, name, text, MethodKind.Conversion,
            compound: false, isAbstract: false);
    }

    private void ValidateOperatorModifiers(BaseMethodDeclarationSyntax declaration, string text, SyntaxToken keyword, bool compound)
    {
        var modifiers = declaration.Modifiers;
        ReportPartialModifierNotSupported(modifiers, "operator", text);
        var hasStatic = modifiers.Any(static m => m.Kind == SyntaxKind.StaticKeyword);
        var allowsInterface = !compound && declaration is OperatorDeclarationSyntax;
        if (_containingType.TypeKind is not (TypeKind.Class or TypeKind.Struct) &&
            !(allowsInterface && _containingType.TypeKind == TypeKind.Interface))
            _diagnostics.ReportOperatorDeclarationMustBeInClassOrStruct(text, keyword.GetLocation());

        if (compound)
        {
            if (hasStatic)
                _diagnostics.ReportModifierNotValidOnMember("static", "compound operator", text, keyword.GetLocation());
            if (IsExtensionContainer)
                _diagnostics.ReportOperatorNotSupportedInExtensions(text, keyword.GetLocation());
            if (_containingType.IsStatic)
                _diagnostics.ReportStaticClassCannotContainInstanceMember(_containingType.Name, text, keyword.GetLocation());
            foreach (var modifier in modifiers)
            {
                if (modifier.Kind is SyntaxKind.OpenKeyword or SyntaxKind.OverrideKeyword or SyntaxKind.AbstractKeyword)
                    _diagnostics.ReportModifierNotValidOnMember(modifier.Text, "compound operator", text, modifier.GetLocation());
            }
        }
        else if (!hasStatic)
            _diagnostics.ReportOperatorMustBeStatic(text, keyword.GetLocation());

        if (AccessibilityUtilities.DetermineAccessibility(modifiers, GetDefaultMemberAccessibility()) != Accessibility.Public)
            _diagnostics.ReportOperatorMustBePublic(text, keyword.GetLocation());
    }

    private SourceMethodSymbol GetOrCreateOperator(BaseMethodDeclarationSyntax declaration, string name, MethodKind kind,
        bool compound, bool isAbstract)
    {
        foreach (var member in _containingType.GetMembers(name))
            if (member is SourceMethodSymbol method && method.MethodKind == kind && IsSameEffectiveDeclaration(method, declaration))
                return method;

        return new SourceMethodSymbol(name, BindingRuntime.GetSpecialType(SpecialType.System_Unit),
            ImmutableArray<SourceParameterSymbol>.Empty, _containingType, _containingType, CurrentNamespace!.AsSourceNamespace(),
            [declaration.GetLocation()], [declaration.GetReference()], isStatic: !compound,
            methodKind: kind, isAbstract: isAbstract, declaredAccessibility: Accessibility.Public);
    }

    private MethodBinder BindOperatorSignature(BaseMethodDeclarationSyntax declaration, SyntaxToken token,
        ArrowTypeClauseSyntax? result, string name, string text, MethodKind kind, bool compound, bool isAbstract)
    {
        var symbol = GetOrCreateOperator(declaration, name, kind, compound, isAbstract);
        // Operators have no method type parameter list. Only an extension can supply a receiver prefix.
        if (IsExtensionContainer && !_containingType.TypeParameters.IsDefaultOrEmpty &&
            !AreMethodTypeParametersInitialized(symbol.TypeParameters, declaredCount: 0, hasExtension: true))
            symbol.SetTypeParameters(CreateExtensionTypeParameters(symbol));

        var binder = new MethodBinder(symbol, this);
        var returnType = result is null ? BindingRuntime.GetSpecialType(SpecialType.System_Unit)
            : ResolveTypeSyntaxForSignature(binder, result.Type, RefKind.None);
        if (compound && result is not null && returnType.SpecialType is not (SpecialType.System_Unit or SpecialType.System_Void))
            _diagnostics.ReportCompoundOperatorMustReturnUnit(text, result.GetLocation());

        var displayName = kind == MethodKind.Conversion ? text : $"operator {text}";
        var memberName = GetMemberDisplayName(displayName);
        ValidateTypeAccessibility(returnType, Accessibility.Public, "operator", memberName,
            "return", result?.Type.GetLocation() ?? token.GetLocation());

        var syntax = declaration.ParameterList.Parameters;
        var signature = new (TypeSymbol type, RefKind refKind)[syntax.Count];
        var parameters = ImmutableArray.CreateBuilder<SourceParameterSymbol>(syntax.Count);
        var seenOptional = false;
        for (var i = 0; i < syntax.Count; i++)
        {
            var parameter = syntax[i];
            var identifier = parameter.Identifier;
            var parameterName = identifier.ValueText;
            var typeSyntax = parameter.TypeAnnotation?.Type;
            ReportParameterModifierByRefTypeConflictIfNeeded(parameter);
            var refKind = ParameterSyntaxUtilities.GetRefKind(parameter);
            if (compound && refKind != RefKind.None)
                _diagnostics.ReportCompoundOperatorParameterMustBeValue(text, parameter.GetLocation());

            if (typeSyntax is null)
                _diagnostics.ReportParameterTypeAnnotationRequired(parameterName, identifier.GetLocation());
            var declared = typeSyntax is null ? Compilation.ErrorTypeSymbol
                : ResolveParameterTypeSyntaxForSignature(binder, typeSyntax, refKind);
            var type = VariadicParameters.Normalize(Compilation, parameter, declared, parameterName, _diagnostics, out var isVarParams);
            var keyword = parameter.BindingKeyword;
            if (keyword.Kind is SyntaxKind.LetKeyword or SyntaxKind.ValKeyword or SyntaxKind.VarKeyword)
                _diagnostics.ReportParameterBindingKeywordNotAllowed(keyword.Text, parameterName, keyword.GetLocation());

            ValidateTypeAccessibility(type, Accessibility.Public, "operator", memberName,
                $"parameter '{parameterName}'", typeSyntax?.GetLocation() ?? identifier.GetLocation());
            signature[i] = (type, refKind);
            var value = ParameterDefaults.Process(parameter, type, parameterName, _diagnostics, ref seenOptional, context: this);
            parameters.Add(new SourceParameterSymbol(parameterName, type, symbol, _containingType, CurrentNamespace!.AsSourceNamespace(),
                [identifier.GetLocation()], [parameter.GetReference()], refKind, value.HasExplicitDefaultValue,
                value.ExplicitDefaultValue, refKind is RefKind.Ref or RefKind.Out, isVarParams,
                ParameterSyntaxUtilities.GetScopedKind(parameter, type, _diagnostics)));
        }

        if (declaration is OperatorDeclarationSyntax op)
        {
            if (token.Kind is SyntaxKind.TrueKeyword or SyntaxKind.FalseKeyword)
            {
                if (returnType.SpecialType != SpecialType.System_Boolean || signature.Length != 1 ||
                    signature[0].refKind != RefKind.None ||
                    !SymbolEqualityComparer.Default.Equals(signature[0].type.GetNonNullableType(), _containingType))
                    _diagnostics.ReportTruthOperatorInvalidSignature(text, op.GetLocation());

                var partner = token.Kind == SyntaxKind.TrueKeyword ? SyntaxKind.FalseKeyword : SyntaxKind.TrueKeyword;
                if (signature.Length != 1 || !HasTruthOperatorPartner(op, partner, signature[0].type, binder))
                    _diagnostics.ReportTruthOperatorPairRequired(text, OperatorFacts.GetDisplayText(partner), op.GetLocation());
            }

            if (op.CheckedKeyword.Kind == SyntaxKind.CheckedKeyword)
            {
                var valid = OperatorFacts.TryGetUserDefinedOperatorInfo(token.Kind, signature.Length, out var ordinary);
                ValidateCheckedOperatorPair(op, valid ? ordinary.MetadataName : text, text, returnType, signature, binder, !compound);
            }
        }
        else if (declaration is ConversionOperatorDeclarationSyntax conversion && conversion.CheckedKeyword.Kind == SyntaxKind.CheckedKeyword)
        {
            OperatorFacts.TryGetConversionOperatorMetadataName(token.Kind, out var ordinary);
            ValidateCheckedOperatorPair(conversion, ordinary, text, returnType, signature, binder, isStatic: true);
        }

        CheckForDuplicateSignature(name, displayName, signature, token.GetLocation(), declaration,
            conversionReturnType: kind == MethodKind.Conversion ? returnType : null);
        symbol.SetReturnType(returnType);
        symbol.SetParameters(parameters.MoveToImmutable());
        return binder;
    }
}
