namespace Raven.CodeAnalysis.Symbols;

internal sealed class UnsupportedTupleSignatureType(NamespaceSymbol containingNamespace)
    : ErrorTypeSymbolImplementation("invalid tuple name metadata", containingNamespace, [], []);
