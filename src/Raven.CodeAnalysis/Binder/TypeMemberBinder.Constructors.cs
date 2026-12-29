using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal partial class TypeMemberBinder
{
    public MethodBinder BindConstructorDeclaration(ConstructorDeclarationSyntax ctorDecl)
    {
        var modifiers = ctorDecl.Modifiers;
        ReportPartialModifierNotSupported(modifiers, "constructor", _containingType.Name);
        ReportRedundantPublicModifierIfNeeded(modifiers);
        var isStatic = modifiers.Any(static m => m.Kind == SyntaxKind.StaticKeyword);
        var accessibility = isStatic ? Accessibility.Private :
            AccessibilityUtilities.DetermineAccessibility(modifiers, GetDefaultMemberAccessibility());
        ReportInstanceMemberInStaticTypeIfNeeded(isStatic, "init", ctorDecl.GetLocation());

        var name = isStatic ? ".cctor" : ".ctor";
        var kind = isStatic ? MethodKind.StaticConstructor : MethodKind.Constructor;
        var syntax = ctorDecl.ParameterList.Parameters;
        var signature = new (TypeSymbol, RefKind)[syntax.Count];
        var variadic = new bool[syntax.Count];
        var memberName = GetMemberDisplayName(".ctor");
        for (var i = 0; i < syntax.Count; i++)
        {
            var parameter = syntax[i];
            var identifier = parameter.Identifier;
            var parameterName = identifier.ValueText;
            var typeSyntax = parameter.TypeAnnotation?.Type;
            ReportParameterModifierByRefTypeConflictIfNeeded(parameter);
            var refKind = ParameterSyntaxUtilities.GetRefKind(parameter);
            if (typeSyntax is null)
                _diagnostics.ReportParameterTypeAnnotationRequired(parameterName, identifier.GetLocation());
            var declared = typeSyntax is null ? Compilation.ErrorTypeSymbol :
                ResolveParameterTypeSyntaxForSignature(this, typeSyntax, refKind);
            var type = VariadicParameters.Normalize(Compilation, parameter, declared, parameterName, _diagnostics, out variadic[i]);
            var keyword = parameter.BindingKeyword;
            if (refKind == RefKind.None && keyword.Kind is SyntaxKind.ValKeyword or SyntaxKind.VarKeyword)
                _diagnostics.ReportConstructorParameterPromotionRequiresPrimaryConstructor(parameterName, keyword.Text, keyword.GetLocation());
            else if (keyword.Kind is SyntaxKind.LetKeyword or SyntaxKind.ValKeyword or SyntaxKind.VarKeyword)
                _diagnostics.ReportParameterBindingKeywordNotAllowed(keyword.Text, parameterName, keyword.GetLocation());

            ValidateTypeAccessibility(type, accessibility, "constructor", memberName,
                $"parameter '{parameterName}'", typeSyntax?.GetLocation() ?? identifier.GetLocation());
            signature[i] = (type, refKind);
        }

        // Creating the symbol registers it, so check the signature first.
        CheckForDuplicateSignature(name, _containingType.Name, signature, ctorDecl.GetLocation(), ctorDecl);
        var symbol = FindDeclaredConstructor(ctorDecl, name, kind) ?? CreateLifecycleMethod(ctorDecl, name, kind, accessibility);
        var parameters = ImmutableArray.CreateBuilder<SourceParameterSymbol>(syntax.Count);
        var seenOptional = false;
        for (var i = 0; i < syntax.Count; i++)
        {
            var parameter = syntax[i];
            var identifier = parameter.Identifier;
            var (type, refKind) = signature[i];
            var value = ParameterDefaults.Process(parameter, type, identifier.ValueText, _diagnostics, ref seenOptional, context: this);
            parameters.Add(new SourceParameterSymbol(identifier.ValueText, type, symbol, _containingType,
                CurrentNamespace!.AsSourceNamespace(), [identifier.GetLocation()], [parameter.GetReference()],
                refKind, value.HasExplicitDefaultValue, value.ExplicitDefaultValue, refKind is RefKind.Ref or RefKind.Out,
                variadic[i], ParameterSyntaxUtilities.GetScopedKind(parameter, type, _diagnostics)));
        }

        symbol.SetParameters(parameters.MoveToImmutable());
        RequiredSemanticModel.RegisterMethodSymbol(ctorDecl, symbol);
        // Resolve instance initializers after all members, including forward declarations, are registered.
        if (ctorDecl.Initializer is { } initializer)
        {
            symbol.MarkConstructorInitializerSyntax();
            if (isStatic)
                _diagnostics.ReportConstructorInitializerNotAllowedOnStaticConstructor(initializer.Keyword.GetLocation());
        }

        return new MethodBinder(symbol, this);
    }

    private SourceMethodSymbol? FindDeclaredConstructor(ConstructorDeclarationSyntax declaration, string name, MethodKind kind)
    {
        foreach (var member in _containingType.GetMembers(name))
            if (member is SourceMethodSymbol method && method.MethodKind == kind && SymbolDeclarationUtilities.HasDeclaringSpan(method, declaration))
                return method;

        return null;
    }
}
