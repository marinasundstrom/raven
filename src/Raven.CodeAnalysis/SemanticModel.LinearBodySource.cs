using Raven.CodeAnalysis.CodeGen.Portable;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

public partial class SemanticModel : LinearBodySource
{
    TypeSymbol LinearBodySource.UnitType => Compilation.GetSpecialType(SpecialType.System_Unit);

    BoundBlockStatement? LinearBodySource.SynthesizedBody(MethodSymbol method) =>
        Compilation.GetSynthesizedMethodBody(Compilation, method, BoundTreeView.Lowered);

    BoundBlockStatement? LinearBodySource.Block(SyntaxNode syntax, BoundTreeView view) =>
        GetBoundNode(syntax, view) as BoundBlockStatement;
}
