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
        foreach (var entry in Collect(compilation.GetSourceGlobalNamespace(), EnumerateMacroSymbols(compilation), includeMarkdown))
            yield return entry;
    }

    private static IEnumerable<Symbol> EnumerateMacroSymbols(Compilation compilation)
    {
        foreach (var tree in compilation.MacroSyntaxTrees)
        {
            var semanticModel = compilation.GetSemanticModel(tree);
            foreach (var declaration in tree.GetRoot().DescendantNodesAndSelf().OfType<MacroDeclarationSyntax>())
            {
                if (semanticModel.GetDeclaredSymbol(declaration) is { } symbol)
                    yield return symbol;
            }
        }
    }

    private static ImmutableArray<DocumentationEmissionEntry> GetEntries(Compilation compilation, bool includeMarkdown)
    {
        var cache = s_entryCache.GetValue(compilation, static compilation => new DocumentationEmissionEntryCache(compilation));
        return includeMarkdown ? cache.WithMarkdown.Value : cache.WithoutMarkdown.Value;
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
