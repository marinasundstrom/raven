using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal readonly record struct BoundArgument(
    BoundExpression Expression,
    RefKind RefKind,
    string? Name,
    SyntaxNode? Syntax = null,
    bool IsSpread = false)
{
    public TypeSymbol? Type => Expression.Type;
}
