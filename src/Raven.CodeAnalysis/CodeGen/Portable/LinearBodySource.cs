using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.CodeGen.Portable;

// Keep semantic-model lookups lazy. Prepared and nested bodies need no syntax lookup.
internal interface LinearBodySource
{
    TypeSymbol UnitType { get; }

    BoundBlockStatement? SynthesizedBody(MethodSymbol method);

    BoundBlockStatement? Block(SyntaxNode syntax, BoundTreeView view);
}
