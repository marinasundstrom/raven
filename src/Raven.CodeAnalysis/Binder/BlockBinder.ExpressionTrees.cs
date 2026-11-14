using System;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

partial class BlockBinder
{
    private static bool TryGetExpressionTreeDelegateType(TypeSymbol type, [System.Diagnostics.CodeAnalysis.NotNullWhen(true)] out NamedTypeSymbol? delegateType)
        => ExpressionTreeTypes.TryGetDelegateType(type, out delegateType);
}
