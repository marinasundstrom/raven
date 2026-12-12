using System.Diagnostics.CodeAnalysis;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal interface SourceDeclarationLookup<TModel> where TModel : class
{
    TModel? GetDeclarationModel(SyntaxTree tree);
}

public partial class Compilation
{
    internal bool UsesDeferredSourceAttributes
        => Options.TargetPlatform == TargetPlatform.NeoCLR && Options.MetadataImportOptions?.UseSourceCore == true;

    internal static SourceAttributeDeclarationContext GetSourceAttributeContext(Symbol owner)
        => new(owner is SynthesizedNamespaceMembersClassSymbol,
            owner is SourceMethodSymbol { MethodKind: MethodKind.Constructor },
            owner is UnionCaseTypeSymbol,
            owner is SourcePropertySymbol,
            owner is SourceEventSymbol,
            owner is FieldSymbol { AssociatedSymbol: SourcePropertySymbol { EmitAsFieldOnly: true } });

    internal bool TryResolveSourceDeclaration<TModel>(
        SourceDeclarationLookup<TModel> lookup, SyntaxReference reference,
        [NotNullWhen(true)] out SyntaxNode? syntax,
        [NotNullWhen(true)] out TModel? model) where TModel : class
    {
        syntax = null;
        model = null;
        var tree = reference.SyntaxTree;
        if (lookup.GetDeclarationModel(tree) is { } current)
        {
            if (reference.GetSyntax() is not { } node)
                return false;

            syntax = node;
            model = current;
            return true;
        }

        var path = tree.FilePath;
        if (string.IsNullOrWhiteSpace(path) || reference.GetSyntax() is not { } stale)
            return false;

        // Only materialize a model after identifying a unique replacement declaration.
        SyntaxNode? match = null;
        foreach (var candidate in SyntaxTrees)
        {
            if (!string.Equals(candidate.FilePath, path, StringComparison.OrdinalIgnoreCase))
                continue;

            var root = candidate.GetRoot();
            if (!root.FullSpan.Contains(reference.Span))
                continue;

            var node = root.FindNode(reference.Span, getInnermostNodeForTie: true);
            while (node is not null && (node.Kind != stale.Kind || node.Span != reference.Span))
                node = node.Parent;

            if (node is null)
                continue;
            if (match is not null && !ReferenceEquals(match.SyntaxTree, candidate))
                return false;

            match = node;
        }

        if (match?.SyntaxTree is not { } replacement || lookup.GetDeclarationModel(replacement) is not { } resolved)
            return false;

        syntax = match;
        model = resolved;
        return true;
    }
}
