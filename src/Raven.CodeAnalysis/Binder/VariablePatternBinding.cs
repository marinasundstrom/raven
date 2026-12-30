using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface VariablePatternServices : DeclarationPatternServices
{
    SyntaxKind AmbientKeyword { get; }
    PositionalPatternServices Positional { get; }
    TypeSymbol ResolveAnnotation(TypeSyntax syntax);
    bool PatternMatches(TypeSymbol input, TypeSymbol declared);
    void ReportMismatch(TypeSymbol input, TypeSymbol declared, Location location);
    void CacheDesignation(VariableDesignationSyntax syntax, BoundDesignator designator);
}

internal static class VariablePatternBinding
{
    internal static BoundPattern Bind(VariablePatternServices services, DiagnosticBag diagnostics,
        VariablePatternSyntax syntax, TypeSymbol? expected)
        => BindVariable(services, diagnostics, syntax.Designation, Mutable(syntax.BindingKeyword, services.AmbientKeyword), expected);

    internal static BoundPattern BindVariable(VariablePatternServices services, DiagnosticBag diagnostics,
        VariableDesignationSyntax syntax, bool mutable, TypeSymbol? expected)
    {
        var input = expected ?? services.ObjectType;
        switch (syntax)
        {
            case ParenthesizedVariableDesignationSyntax tuple:
                return PositionalPatternBinding.BindVariables(services.Positional, diagnostics, tuple, input, mutable, assignment: false);
            case TypedVariableDesignationSyntax typed:
                CheckKeywords(diagnostics, typed, BlockDeclarationSyntax.IsDeclarationBindingKeyword(services.AmbientKeyword));
                var annotation = typed.TypeAnnotation.Type;
                var declared = services.ResolveAnnotation(annotation);
                var source = TypeSymbolNormalization.NormalizeForInference(input).GetNonNullableType();
                if (!services.PatternMatches(source, declared.GetNonNullableType()))
                    services.ReportMismatch(source, declared, annotation.GetLocation());
                return BindVariable(services, diagnostics, typed.Designation, mutable, declared);
            case SingleVariableDesignationSyntax single:
                var type = TypeSymbolNormalization.NormalizeForInference(input);
                if (type.TypeKind == TypeKind.Error)
                    type = services.ErrorType;
                if (single.Identifier.IsMissing || single.Identifier.Text == "_")
                    return new BoundDiscardPattern(type);

                if (HasKeyword(single.BindingKeyword))
                    mutable = single.BindingKeyword.Kind == SyntaxKind.VarKeyword;
                type = services.AccessibleType(type, single.Identifier.GetLocation());
                return new BoundDeclarationPattern(type, services.Capture(single, single.Identifier.ValueText, mutable, type));
            default:
                return new BoundDiscardPattern(input);
        }
    }

    internal static BoundDesignator? BindStandalone(VariablePatternServices services, DiagnosticBag diagnostics,
        SingleVariableDesignationSyntax single)
    {
        var identifier = single.Identifier;
        if (identifier.IsMissing || identifier.Text == "_" || string.IsNullOrEmpty(identifier.ValueText))
            return null;

        var type = services.ObjectType;
        for (var node = single.Parent; node is not null; node = node.Parent)
        {
            if (node is TypedVariableDesignationSyntax typed)
            {
                if (!HasKeyword(single.BindingKeyword) && !BlockDeclarationSyntax.IsDeclarationBindingKeyword(services.AmbientKeyword) &&
                    !HasEnclosingKeyword(typed))
                    diagnostics.ReportPatternTypedBindingRequiresKeyword(identifier.ValueText,
                        typed.TypeAnnotation.Type.ToString(), identifier.GetLocation());
                type = services.ResolveAnnotation(typed.TypeAnnotation.Type);
                break;
            }
            if (node is DeclarationPatternSyntax declaration)
            {
                type = services.ResolveAnnotation(declaration.Type);
                break;
            }
            if (node is PatternSyntax)
                break;
        }

        type = services.AccessibleType(type, identifier.GetLocation());
        var mutable = !single.BindingKeyword.IsMissing && single.BindingKeyword.Kind == SyntaxKind.VarKeyword;
        return services.Capture(single, identifier.ValueText, mutable, type);
    }

    internal static BoundDesignator? BindWhole(VariablePatternServices services, VariableDesignationSyntax? syntax, TypeSymbol expected)
    {
        if (syntax is null)
            return null;

        var type = services.AccessibleType(expected, syntax.GetLocation());
        switch (syntax)
        {
            case SingleVariableDesignationSyntax single:
                var identifier = single.Identifier;
                if (!identifier.IsMissing && !string.IsNullOrEmpty(identifier.ValueText) && identifier.Text != "_")
                    return services.Capture(single, identifier.ValueText, Mutable(single.BindingKeyword, services.AmbientKeyword), type);

                var discard = new BoundDiscardDesignator(type);
                services.CacheDesignation(single, discard);
                return discard;
            case TypedVariableDesignationSyntax typed:
                var declared = services.ResolveAnnotation(typed.TypeAnnotation.Type);
                var inner = BindWhole(services, typed.Designation, declared);
                if (inner is not null)
                    services.CacheDesignation(typed, inner);
                return inner;
            default:
                return null;
        }
    }

    internal static BoundPattern BindNamedElement(VariablePatternServices services, DiagnosticBag diagnostics,
        PositionalPatternElementSyntax element, BoundPattern pattern)
    {
        if (element.NameColon?.Name is not { } name || name.Identifier.IsMissing ||
            pattern is not BoundDeclarationPattern { Designator: BoundDiscardDesignator } declaration)
            return pattern;

        var identifier = name.Identifier;
        var type = declaration.DeclaredType;
        diagnostics.ReportPatternTypedBindingRequiresKeyword(identifier.ValueText,
            type.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat), identifier.GetLocation());
        var capture = services.Capture(name, identifier.ValueText, false, type);
        return new BoundDeclarationPattern(type, capture, declaration.Reason);
    }

    internal static void CheckKeywords(DiagnosticBag diagnostics, TypedVariableDesignationSyntax typed, bool ambient)
    {
        // A named entry has its own binding context. Its label cannot supply a binding keyword.
        if (typed.Parent is VariablePatternSyntax { Parent: PositionalPatternElementSyntax { NameColon: not null } or PropertySubpatternSyntax or DictionaryPatternEntrySyntax })
            ambient = false;
        if (ambient || HasEnclosingKeyword(typed))
            return;

        CheckInner(diagnostics, typed.Designation, typed.TypeAnnotation.Type);
    }

    private static void CheckInner(DiagnosticBag diagnostics, VariableDesignationSyntax syntax, TypeSyntax annotation)
    {
        switch (syntax)
        {
            case SingleVariableDesignationSyntax single:
                var identifier = single.Identifier;
                if (!identifier.IsMissing && identifier.Text != "_" && !string.IsNullOrEmpty(identifier.ValueText) &&
                    !HasKeyword(single.BindingKeyword))
                    diagnostics.ReportPatternTypedBindingRequiresKeyword(identifier.ValueText, annotation.ToString(), identifier.GetLocation());
                break;
            case ParenthesizedVariableDesignationSyntax tuple:
                foreach (var child in tuple.Variables)
                    CheckInner(diagnostics, child, annotation);
                break;
            case TypedVariableDesignationSyntax nested:
                CheckInner(diagnostics, nested.Designation, nested.TypeAnnotation.Type);
                break;
        }
    }

    private static bool HasEnclosingKeyword(TypedVariableDesignationSyntax typed)
    {
        for (var node = typed.Parent; node is not null; node = node.Parent)
        {
            if (node is PatternSyntax pattern)
                return pattern is VariablePatternSyntax variable && HasKeyword(variable.BindingKeyword);
        }
        return false;
    }

    private static bool HasKeyword(SyntaxToken token)
        => !token.IsMissing && token.Kind != SyntaxKind.None;

    private static bool Mutable(SyntaxToken token, SyntaxKind ambient)
        => token.Kind == SyntaxKind.VarKeyword || token.Kind == SyntaxKind.None && ambient == SyntaxKind.VarKeyword;
}
