namespace Raven.CodeAnalysis;

public partial class SemanticModel
{
    private static TypeSymbol? GetTypeFromSymbol(Symbol? symbol)
        => SymbolTypeFacts.GetTypeFromSymbol(symbol);
}
