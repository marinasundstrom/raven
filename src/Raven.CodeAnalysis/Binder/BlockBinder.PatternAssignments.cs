using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

partial class BlockBinder : PatternAssignmentServices
{
    private BoundPattern BindPatternForAssignment(PatternSyntax syntax, TypeSymbol input, SyntaxNode node, SyntaxKind keyword)
        => PatternAssignmentBinding.Bind(this, _diagnostics, syntax, input, node, keyword);

    private BoundPattern BindVariableDesignationForAssignment(VariableDesignationSyntax syntax, TypeSymbol input, bool isMutable)
        => PatternAssignmentBinding.BindDesignation(this, _diagnostics, syntax, input, isMutable ? SyntaxKind.VarKeyword : SyntaxKind.LetKeyword);

    BoundPattern PatternAssignmentServices.BindStructural(PatternSyntax syntax, TypeSymbol input, SyntaxKind keyword)
        => BindStructuralParameterPattern(syntax, input, keyword);

    bool PatternAssignmentServices.IsRefutable(TypeSymbol input, BoundPattern pattern)
        => ParameterPatternCoverage.FindFailure(this, input, pattern) is not null;

    void PatternAssignmentServices.Register(BoundPattern pattern) => RegisterConditionLocals(pattern);

    protected override BoundExpression BindPatternAssignment(PatternSyntax patternSyntax, BoundExpression right,
        SyntaxNode node, SyntaxKind declarationBindingKeywordKind = SyntaxKind.None)
        => PatternAssignmentBinding.BindAssignment(this, _diagnostics, patternSyntax, right, node, declarationBindingKeywordKind);

    BoundNodeFactory PatternAssignmentServices.Factory => BoundFactory;

    DeconstructionAssignmentServices PatternAssignmentServices.Stores => this;

    DeconstructionAssignmentContext? PatternAssignmentServices.CurrentAssignment { get; set; }

    LocalSymbol? PatternAssignmentServices.LookupLocal(string name)
        => _locals.TryGetValue(name, out var local) ? local.Symbol : LookupSymbol(name) as LocalSymbol;

    TypeSymbol PatternAssignmentServices.ResolveStorage(TypeSyntax syntax, Location location)
        => EnsureTypeValidForStorageLocation(EnsureTypeAccessible(ResolveTypeSyntaxOrError(syntax), location), location);

    bool PatternAssignmentServices.CanAssign(TypeSymbol target, TypeSymbol source)
        => IsAssignable(target, source, out _);

    void PatternAssignmentServices.ReportAssignmentMismatch(TypeSymbol source, TypeSymbol target, Location location)
        => ReportCannotAssignFromTypeToType(source, target, location);
}
