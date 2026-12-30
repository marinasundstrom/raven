using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.CodeGen.Portable;

internal readonly struct SemanticModelBodySource(SemanticModel model) : LinearBodySource
{
    public TypeSymbol UnitType => model.Compilation.GetSpecialType(SpecialType.System_Unit);

    public BoundBlockStatement? SynthesizedBody(MethodSymbol method) =>
        model.Compilation.GetSynthesizedMethodBody(model.Compilation, method, BoundTreeView.Lowered);

    public BoundBlockStatement? Block(SyntaxNode syntax, BoundTreeView view) =>
        model.GetBoundNode(syntax, view) as BoundBlockStatement;
}
