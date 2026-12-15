using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface PatternAssignmentServices : PatternBindingServices
{
    BoundPattern BindStructural(PatternSyntax syntax, TypeSymbol input, SyntaxKind keyword);
    bool IsRefutable(TypeSymbol input, BoundPattern pattern);
    void Register(BoundPattern pattern);
    BoundNodeFactory Factory { get; }
    DeconstructionAssignmentServices Stores { get; }
    DeconstructionAssignmentContext? CurrentAssignment { get; set; }
    LocalSymbol? LookupLocal(string name);
    TypeSymbol ResolveStorage(TypeSyntax syntax, Location location);
    bool CanAssign(TypeSymbol target, TypeSymbol source);
    void ReportAssignmentMismatch(TypeSymbol source, TypeSymbol target, Location location);
}

internal static class PatternAssignmentBinding
{
    internal static BoundExpression BindAssignment(PatternAssignmentServices services, DiagnosticBag diagnostics,
        PatternSyntax syntax, BoundExpression right, SyntaxNode node, SyntaxKind keyword)
    {
        var input = right.Type ?? services.Declarations.ErrorType;
        var context = keyword == SyntaxKind.None ? new DeconstructionAssignmentContext(services.Stores) : null;
        var pattern = BindInContext(services, diagnostics, syntax, input, node, keyword, context);
        if (pattern.Reason == BoundExpressionReason.UnsupportedOperation)
            return services.Factory.ErrorExpression(reason: BoundExpressionReason.UnsupportedOperation);

        var type = right.Type ?? pattern.Type ?? input;
        var assignment = services.Factory.CreatePatternAssignmentExpression(type, pattern, right);
        return context?.Complete(assignment) ?? assignment;
    }

    private static BoundPattern BindInContext(PatternAssignmentServices services, DiagnosticBag diagnostics,
        PatternSyntax syntax, TypeSymbol input, SyntaxNode node, SyntaxKind keyword, DeconstructionAssignmentContext? context)
    {
        // A nested declaration must not write through the enclosing assignment.
        var previous = services.CurrentAssignment;
        try
        {
            services.CurrentAssignment = context;
            return Bind(services, diagnostics, syntax, input, node, keyword);
        }
        finally
        {
            services.CurrentAssignment = previous;
        }
    }

    private static BoundPattern BindExisting(PatternAssignmentServices services, DiagnosticBag diagnostics,
        SyntaxToken identifier, TypeSymbol input)
    {
        if (services.CurrentAssignment is { } context)
        {
            // Keep the original position for ordinary assignment diagnostics.
            var target = (IdentifierNameSyntax)SyntaxFactory.IdentifierName(identifier).Green
                .CreateRed(identifier.Parent, identifier.Position);
            return context.BindTarget(target, input);
        }

        var name = identifier.ValueText;
        if (services.LookupLocal(name) is not { } local)
        {
            diagnostics.ReportTheNameDoesNotExistInTheCurrentContext(name, identifier.GetLocation());
            return new BoundDiscardPattern(services.Declarations.ErrorType, BoundExpressionReason.NotFound);
        }

        var type = local.Type ?? services.Declarations.ErrorType;
        var designator = new BoundSingleVariableDesignator(local);
        if (!local.IsMutable)
        {
            diagnostics.ReportThisValueIsNotMutable(identifier.GetLocation());
            return new BoundDeclarationPattern(type, designator, BoundExpressionReason.UnsupportedOperation);
        }

        var source = input.UnwrapLiteralType() ?? input;
        if (type.TypeKind != TypeKind.Error && source.TypeKind != TypeKind.Error && !services.CanAssign(type, source))
        {
            services.ReportAssignmentMismatch(source, type, identifier.GetLocation());
            return new BoundDeclarationPattern(type, designator, BoundExpressionReason.TypeMismatch);
        }

        if (identifier.Parent is SingleVariableDesignationSyntax single)
            services.CacheDesignation(single, designator);
        return new BoundDeclarationPattern(type, designator);
    }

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
            ConstantPatternSyntax { Expression: IdentifierNameSyntax name } => BindName(services, diagnostics, name, input, keyword),
            ConstantPatternSyntax constant => services.CurrentAssignment?.BindTarget(constant.Expression, input) ?? Invalid(services, diagnostics, node),
            DeclarationPatternSyntax { Type: IdentifierNameSyntax name } declaration
                when Missing(declaration.Designation) && !string.IsNullOrEmpty(name.Identifier.ValueText)
                => BindName(services, diagnostics, name, input, keyword),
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
                    : BindExisting(services, diagnostics, single.Identifier, input);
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

    private static BoundPattern BindName(PatternAssignmentServices services, DiagnosticBag diagnostics, IdentifierNameSyntax name, TypeSymbol input, SyntaxKind keyword)
    {
        var identifier = name.Identifier;
        if (string.IsNullOrEmpty(identifier.ValueText) || identifier.Text == "_")
            return new BoundDiscardPattern(Canonical(services, input));
        return BlockDeclarationSyntax.IsDeclarationBindingKeyword(keyword)
            ? Declare(services, name, identifier, input, keyword)
            : BindExisting(services, diagnostics, identifier, input);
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
