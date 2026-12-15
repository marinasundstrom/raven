using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface PatternAssignmentServices : PatternBindingServices
{
    BoundPattern BindStructural(PatternSyntax syntax, TypeSymbol input, SyntaxKind keyword);
    bool IsRefutable(TypeSymbol input, BoundPattern pattern);
    void Register(BoundPattern pattern);
    BoundPattern? BindTarget(ExpressionSyntax syntax, TypeSymbol input);
    BoundPattern BindExisting(SyntaxToken identifier, TypeSymbol input);
    TypeSymbol ResolveStorage(TypeSyntax syntax, Location location);
    bool CanAssign(TypeSymbol target, TypeSymbol source);
    void ReportAssignmentMismatch(TypeSymbol source, TypeSymbol target, Location location);
}

internal static class PatternAssignmentBinding
{
    internal static BoundPattern Bind(PatternAssignmentServices services, DiagnosticBag diagnostics,
        PatternSyntax syntax, TypeSymbol input, SyntaxNode node, SyntaxKind keyword)
    {
        var bound = syntax switch
        {
            ParenthesizedPatternSyntax group => Bind(services, diagnostics, group.Pattern, input, node, keyword),
            NominalDeconstructionPatternSyntax or PropertyPatternSyntax when InParameter(syntax)
                => services.BindStructural(syntax, input, keyword),
            NominalDeconstructionPatternSyntax nominal when BlockDeclarationSyntax.IsDeclarationBindingKeyword(keyword)
                => BindNominal(services, diagnostics, nominal, input, keyword),
            VariablePatternSyntax variable => BindDesignation(services, diagnostics, variable.Designation, input, Keyword(variable, keyword)),
            PositionalPatternSyntax tuple => PositionalPatternBinding.Bind(services, diagnostics, tuple, input, keyword),
            SequencePatternSyntax sequence => SequencePatternBinding.Bind(services, diagnostics, sequence, input, keyword),
            DictionaryPatternSyntax dictionary => DictionaryPatternBinding.Bind(services, diagnostics, dictionary, input, keyword),
            DiscardPatternSyntax => new BoundDiscardPattern(Canonical(services, input)),
            ConstantPatternSyntax { Expression: IdentifierNameSyntax name } => BindName(services, name, input, keyword),
            ConstantPatternSyntax constant => services.BindTarget(constant.Expression, input) ?? Invalid(services, diagnostics, node),
            DeclarationPatternSyntax { Type: IdentifierNameSyntax name } declaration
                when Missing(declaration.Designation) && !string.IsNullOrEmpty(name.Identifier.ValueText)
                => BindName(services, name, input, keyword),
            _ => Invalid(services, diagnostics, node)
        };
        services.CachePattern(syntax, bound);
        return bound;
    }

    private static bool InParameter(PatternSyntax syntax)
    {
        for (var parent = syntax.Parent; parent is not null; parent = parent.Parent)
            if (parent is ParameterSyntax)
                return true;
        return false;
    }

    private static bool Missing(VariableDesignationSyntax? designation)
        => designation is null || designation is SingleVariableDesignationSyntax single &&
            (single.Identifier.IsMissing || single.Identifier.Kind == SyntaxKind.None);

    private static BoundPattern BindNominal(PatternAssignmentServices services, DiagnosticBag diagnostics,
        NominalDeconstructionPatternSyntax syntax, TypeSymbol input, SyntaxKind keyword)
    {
        var pattern = services.BindStructural(syntax, input, keyword);
        if (services.IsRefutable(input, pattern))
        {
            diagnostics.Report(Diagnostic.Create(CompilerDiagnostics.RefutableDeclarationPatternRequiresElse, syntax.GetLocation()));
            return new BoundDiscardPattern(services.Declarations.ErrorType, BoundExpressionReason.UnsupportedOperation);
        }
        services.Register(pattern);
        return pattern;
    }

    private static SyntaxKind Keyword(VariablePatternSyntax syntax, SyntaxKind ambient)
    {
        if (BlockDeclarationSyntax.IsDeclarationBindingKeyword(syntax.BindingKeyword.Kind))
            return syntax.BindingKeyword.Kind;
        if (syntax.Designation is SingleVariableDesignationSyntax single &&
            BlockDeclarationSyntax.IsDeclarationBindingKeyword(single.BindingKeyword.Kind))
            return single.BindingKeyword.Kind;
        return ambient;
    }

    internal static BoundPattern BindDesignation(PatternAssignmentServices services, DiagnosticBag diagnostics,
        VariableDesignationSyntax syntax, TypeSymbol input, SyntaxKind keyword)
    {
        var declaring = BlockDeclarationSyntax.IsDeclarationBindingKeyword(keyword);
        switch (syntax)
        {
            case SingleVariableDesignationSyntax single:
                return declaring ? Declare(services, single, single.Identifier, input, keyword)
                    : services.BindExisting(single.Identifier, input);
            case ParenthesizedVariableDesignationSyntax tuple when declaring:
                return PositionalPatternBinding.BindVariables(services, diagnostics, tuple, input, keyword == SyntaxKind.VarKeyword, true);
            case TypedVariableDesignationSyntax typed:
                VariablePatternBinding.CheckKeywords(diagnostics, typed, declaring);
                var annotation = typed.TypeAnnotation.Type;
                var location = annotation.GetLocation();
                var declared = services.ResolveStorage(annotation, location);
                var source = declaring ? input : input.UnwrapLiteralType() ?? input;
                if (declared.TypeKind != TypeKind.Error && source.TypeKind != TypeKind.Error && !services.CanAssign(declared, source))
                {
                    services.ReportAssignmentMismatch(source, declared, location);
                    if (!declaring)
                        return new BoundDiscardPattern(declared, BoundExpressionReason.TypeMismatch);
                    declared = services.Declarations.ErrorType;
                }
                return BindDesignation(services, diagnostics, typed.Designation, declared, keyword);
            default:
                return Invalid(services, diagnostics, syntax);
        }
    }

    private static BoundPattern BindName(PatternAssignmentServices services, IdentifierNameSyntax name, TypeSymbol input, SyntaxKind keyword)
    {
        var identifier = name.Identifier;
        if (string.IsNullOrEmpty(identifier.ValueText) || identifier.Text == "_")
            return new BoundDiscardPattern(Canonical(services, input));
        return BlockDeclarationSyntax.IsDeclarationBindingKeyword(keyword)
            ? Declare(services, name, identifier, input, keyword)
            : services.BindExisting(identifier, input);
    }

    private static TypeSymbol Canonical(PatternAssignmentServices services, TypeSymbol input)
        => input.TypeKind == TypeKind.Error ? services.Declarations.ErrorType : input;

    private static BoundPattern Declare(PatternAssignmentServices services, SyntaxNode syntax, SyntaxToken identifier,
        TypeSymbol input, SyntaxKind keyword)
    {
        var normalized = Canonical(services, TypeSymbolNormalization.NormalizeForInference(input));
        if (identifier.IsMissing || identifier.Text == "_")
            return new BoundDiscardPattern(normalized);
        var declarations = services.Declarations;
        var type = declarations.AccessibleType(normalized, identifier.GetLocation());
        var designator = declarations.Capture(syntax, identifier.ValueText, keyword == SyntaxKind.VarKeyword, type);
        return new BoundDeclarationPattern(type, designator);
    }

    private static BoundPattern Invalid(PatternAssignmentServices services, DiagnosticBag diagnostics, SyntaxNode node)
    {
        diagnostics.ReportLeftOfAssignmentMustBeAVariablePropertyOrIndexer(node.GetLocation());
        return new BoundDiscardPattern(services.Declarations.ErrorType, BoundExpressionReason.UnsupportedOperation);
    }
}
