namespace Raven.CodeAnalysis.Symbols;

/// <summary>
/// Represents the compiler-owned destination for a submission's trailing value.
/// </summary>
internal sealed class SubmissionResultSymbol(TypeSymbol type, MethodSymbol containingMethod)
    : SymbolBase(SymbolKind.Local, "<submission-result>", containingMethod,
        containingMethod.ContainingType, containingMethod.ContainingNamespace,
        [], [], Accessibility.NotApplicable, addAsMember: false), LocalSymbol
{
    public TypeSymbol Type { get; } = type;

    public ScopedKind ScopedKind => ScopedKind.None;

    public bool IsMutable => false;

    public bool IsConst => false;

    public object? ConstantValue => null;

    public override void Accept(SymbolVisitor visitor)
        => visitor.VisitLocal(this);

    public override TResult Accept<TResult>(SymbolVisitor<TResult> visitor)
        => visitor.VisitLocal(this);
}
