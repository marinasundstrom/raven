namespace Raven.CodeAnalysis;

public static class CompilationExtensions
{
    public static NamespaceSymbol? GetNamespaceSymbol(this Compilation compilation, string? ns)
        => compilation.GetNamespaceSymbolCached(ns);
}
