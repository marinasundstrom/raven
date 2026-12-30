namespace Raven.CodeAnalysis.Symbols;

/// <summary>
/// Represents a variable imported from a script submission's persistent state.
/// </summary>
internal sealed class SubmissionVariableSymbol(LocalSymbol variable, int slot)
    : SymbolBase(SymbolKind.Local, variable.Name, variable.ContainingSymbol,
        variable.ContainingType, variable.ContainingNamespace,
        [.. variable.Locations], [.. variable.DeclaringSyntaxReferences],
        Accessibility.NotApplicable, addAsMember: false), LocalSymbol
{
    internal LocalSymbol OriginalVariable { get; } = variable;

    internal int Slot { get; } = slot;

    public TypeSymbol Type => OriginalVariable.Type;

    public ScopedKind ScopedKind => OriginalVariable.ScopedKind;

    public bool IsMutable => OriginalVariable.IsMutable;

    public bool IsConst => OriginalVariable.IsConst;

    public object? ConstantValue => OriginalVariable.ConstantValue;

    public override AssemblySymbol? ContainingAssembly => OriginalVariable.ContainingAssembly;

    public override ModuleSymbol? ContainingModule => OriginalVariable.ContainingModule;

    public override Symbol UnderlyingSymbol => OriginalVariable;

    public override void Accept(SymbolVisitor visitor)
        => visitor.VisitLocal(this);

    public override TResult Accept<TResult>(SymbolVisitor<TResult> visitor)
        => visitor.VisitLocal(this);
}
