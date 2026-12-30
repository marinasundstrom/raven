namespace Raven.CodeAnalysis.Symbols;

internal partial class ErrorSymbolImplementation(string name, Symbol containingSymbol, Location[] locations, SyntaxReference[] declaringSyntaxReferences)
    : SourceSymbol(SymbolKind.Error, name, containingSymbol, null, null, locations, declaringSyntaxReferences), ErrorSymbol;
