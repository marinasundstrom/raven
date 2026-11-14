using System.Collections.Immutable;
using System.Runtime.CompilerServices;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Documentation;

internal static partial class ExternalDocumentationEmitter
{
    private static readonly ConditionalWeakTable<Compilation, DocumentationEmissionEntryCache> s_entryCache = new();

    public static string WriteDocumentation(Compilation compilation, DocumentationFormat format,
        string outputPath, bool includeMarkdownWhenEmittingXml = true)
        => format == DocumentationFormat.Markdown
            ? WriteMarkdownDocumentation(compilation, outputPath)
            : WriteXmlDocumentation(compilation, outputPath, includeMarkdownWhenEmittingXml);

    public static string WriteMarkdownDocumentation(Compilation compilation, string outputPath)
    {
        var docsRoot = NormalizeMarkdownOutputPath(outputPath);
        return WriteMarkdownDocumentation(compilation.AssemblyName, docsRoot, GetEntries(compilation, includeMarkdown: true));
    }

    public static string WriteXmlDocumentation(Compilation compilation, string outputPath, bool includeMarkdownWhenEmittingXml = true)
    {
        var xmlPath = NormalizeXmlOutputPath(outputPath);
        return WriteXmlDocumentation(compilation.AssemblyName, xmlPath, GetEntries(compilation, includeMarkdownWhenEmittingXml));
    }

    private static IEnumerable<DocumentationEmissionEntry> Collect(Compilation compilation, bool includeMarkdown = true)
    {
        var seen = new HashSet<string>(StringComparer.Ordinal);
        foreach (var symbol in EnumerateDocumentableSymbols(compilation.GetSourceGlobalNamespace()))
        {
            if (TryCreateEntry(symbol, includeMarkdown, seen, out var entry))
                yield return entry;
        }

        foreach (var tree in compilation.MacroSyntaxTrees)
        {
            var semanticModel = compilation.GetSemanticModel(tree);
            foreach (var declaration in tree.GetRoot().DescendantNodesAndSelf().OfType<MacroDeclarationSyntax>())
            {
                if (semanticModel.GetDeclaredSymbol(declaration) is { } symbol &&
                    TryCreateEntry(symbol, includeMarkdown, seen, out var entry))
                {
                    yield return entry;
                }
            }
        }
    }

    private static ImmutableArray<DocumentationEmissionEntry> GetEntries(Compilation compilation, bool includeMarkdown)
    {
        var cache = s_entryCache.GetValue(compilation, static compilation => new DocumentationEmissionEntryCache(compilation));
        return includeMarkdown ? cache.WithMarkdown.Value : cache.WithoutMarkdown.Value;
    }

    private static bool TryCreateEntry(
        Symbol symbol,
        bool includeMarkdown,
        HashSet<string> seen,
        out DocumentationEmissionEntry entry)
    {
        entry = default;

        if (symbol.IsImplicitlyDeclared)
            return false;

        var comment = symbol.GetDocumentationComment();
        if (comment is null || string.IsNullOrWhiteSpace(comment.Content))
            return false;

        if (!includeMarkdown &&
            comment.Format == DocumentationFormat.Markdown &&
            !LooksLikeXmlDocumentation(comment.Content))
        {
            return false;
        }

        if (!DocumentationCommentIdBuilder.TryGetMemberId(symbol, out var memberId))
            return false;

        if (!seen.Add(memberId))
            return false;

        entry = new DocumentationEmissionEntry(memberId, comment);
        return true;
    }

    private static IEnumerable<Symbol> EnumerateDocumentableSymbols(NamespaceSymbol namespaceSymbol)
    {
        foreach (var member in namespaceSymbol.GetMembers())
        {
            switch (member)
            {
                case NamespaceSymbol nestedNamespace:
                    yield return nestedNamespace;
                    foreach (var nested in EnumerateDocumentableSymbols(nestedNamespace))
                        yield return nested;
                    break;
                case NamedTypeSymbol namedType:
                    foreach (var nested in EnumerateDocumentableSymbols(namedType))
                        yield return nested;
                    break;
            }
        }
    }

    private static IEnumerable<Symbol> EnumerateDocumentableSymbols(NamedTypeSymbol typeSymbol)
    {
        yield return typeSymbol;

        foreach (var member in typeSymbol.GetMembers())
        {
            if (member is NamedTypeSymbol nestedType)
            {
                foreach (var nested in EnumerateDocumentableSymbols(nestedType))
                    yield return nested;
                continue;
            }

            if (member is MethodSymbol { AssociatedSymbol: not null })
                continue;

            if (member is not MethodSymbol and not PropertySymbol and not FieldSymbol and not EventSymbol)
                continue;

            yield return member;
        }
    }

    private static bool LooksLikeXmlDocumentation(string content)
    {
        if (string.IsNullOrWhiteSpace(content))
            return false;

        return content.TrimStart().StartsWith("<", StringComparison.Ordinal);
    }

    private sealed class DocumentationEmissionEntryCache
    {
        public DocumentationEmissionEntryCache(Compilation compilation)
        {
            WithMarkdown = new Lazy<ImmutableArray<DocumentationEmissionEntry>>(
                () => Collect(compilation, includeMarkdown: true).ToImmutableArray(),
                LazyThreadSafetyMode.ExecutionAndPublication);
            WithoutMarkdown = new Lazy<ImmutableArray<DocumentationEmissionEntry>>(
                () => Collect(compilation, includeMarkdown: false).ToImmutableArray(),
                LazyThreadSafetyMode.ExecutionAndPublication);
        }

        public Lazy<ImmutableArray<DocumentationEmissionEntry>> WithMarkdown { get; }

        public Lazy<ImmutableArray<DocumentationEmissionEntry>> WithoutMarkdown { get; }
    }
}
