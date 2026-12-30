using System;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Macros;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

public partial class Compilation
{
    private LocalMacroPartitionArtifact? _localMacroPartitionArtifact;

    internal bool HasReusedLocalMacroPartition { get; private set; }

    internal void StoreLocalMacroPartition(LocalMacroPartitionArtifact artifact)
    {
        _localMacroPartitionArtifact = artifact;
        HasReusedLocalMacroPartition = false;
    }

    internal bool RequiresLocalMacroActivation()
    {
        if (_macroSyntaxTrees.Length == 0)
            return false;

        foreach (var tree in _syntaxTrees)
        {
            var root = tree.GetRoot();
            if (root.DescendantNodes().Any(static node =>
                    node is FreestandingMacroExpressionSyntax or FreestandingMacroMemberDeclarationSyntax or FreestandingMacroDeclarationSyntax ||
                    node is AttributeListSyntax { HashToken.Kind: not SyntaxKind.None }))
            {
                return true;
            }
        }

        return false;
    }

    private void TryReuseLocalMacroPartitionFrom(Compilation previousCompilation)
    {
        if (previousCompilation._localMacroPartitionArtifact is not { } artifact ||
            !HasEquivalentLocalMacroPartition(previousCompilation))
        {
            return;
        }

        _localMacroPartitionArtifact = artifact;
        HasReusedLocalMacroPartition = true;
    }

    internal bool HasEquivalentLocalMacroPartition(Compilation previousCompilation)
    {
        if (_macroSyntaxTrees.Length == 0 ||
            _macroSyntaxTrees.Length != previousCompilation._macroSyntaxTrees.Length ||
            !string.Equals(AssemblyName, previousCompilation.AssemblyName, StringComparison.Ordinal) ||
            !ReferenceEquals(Options, previousCompilation.Options) ||
            !_references.SequenceEqual(previousCompilation._references) ||
            !_macroReferences.SequenceEqual(previousCompilation._macroReferences))
        {
            return false;
        }

        for (var index = 0; index < _macroSyntaxTrees.Length; index++)
        {
            if (!HasEquivalentMacroTree(
                    _macroSyntaxTrees[index],
                    previousCompilation._macroSyntaxTrees[index]))
            {
                return false;
            }
        }

        return true;
    }

    private static bool HasEquivalentMacroTree(SyntaxTree current, SyntaxTree previous)
    {
        if (ReferenceEquals(current, previous))
            return true;

        if (!string.Equals(current.FilePath, previous.FilePath, StringComparison.OrdinalIgnoreCase) ||
            !current.Options.IsEquivalentTo(previous.Options))
            return false;

        var left = current.GetRoot();
        var right = previous.GetRoot();
        var source = current.GetText().ToString();
        var prior = previous.GetText().ToString();
        return SameSegments(left.Imports, right.Imports, source, prior) &&
               SameSegments(left.Aliases, right.Aliases, source, prior) &&
               SameSegments(left.AttributeLists, right.AttributeLists, source, prior) &&
               SameSegments(left.Members, right.Members, source, prior);
    }

    private static bool SameSegments<TNode>(SyntaxList<TNode> left, SyntaxList<TNode> right, string source, string prior)
        where TNode : SyntaxNode
    {
        if (left.Count != right.Count)
            return false;

        for (var i = 0; i < left.Count; i++)
        {
            var span = left[i].FullSpan;
            if (span != right[i].FullSpan ||
                string.CompareOrdinal(source, span.Start, prior, span.Start, span.Length) != 0)
                return false;
        }

        return true;
    }

    internal sealed class LocalMacroPartitionArtifact
    {
        private readonly ImmutableArray<Diagnostic> _diagnostics;
        private readonly ImmutableArray<int> _treeIndices;

        internal MacroReference? Reference { get; }

        internal LocalMacroPartitionArtifact(MacroReference? reference, ImmutableArray<Diagnostic> diagnostics,
            SyntaxTree[] authored, SyntaxTree[]? implementation = null, SyntaxTree[]? lowered = null)
        {
            Reference = reference;
            _diagnostics = diagnostics;
            _treeIndices = IndexDiagnostics(diagnostics, authored, implementation, lowered);
        }

        // A partial success can report diagnostics from all three projections of a file.
        private static ImmutableArray<int> IndexDiagnostics(ImmutableArray<Diagnostic> diagnostics,
            SyntaxTree[] authored, SyntaxTree[]? implementation, SyntaxTree[]? lowered)
        {
            if (diagnostics.IsDefaultOrEmpty)
                return [];

            var indices = ImmutableArray.CreateBuilder<int>(diagnostics.Length);
            SyntaxTree? last = null;
            var index = -1;
            foreach (var diagnostic in diagnostics)
            {
                var tree = diagnostic.Location.SourceTree;
                if (!ReferenceEquals(tree, last))
                {
                    last = tree;
                    index = tree is null ? -1 : Array.IndexOf(authored, tree);
                    if (index < 0 && tree is not null && implementation is not null)
                        index = Array.IndexOf(implementation, tree);
                    if (index < 0 && tree is not null && lowered is not null)
                        index = Array.IndexOf(lowered, tree);
                }

                indices.Add(index);
            }

            return indices.MoveToImmutable();
        }

        internal ImmutableArray<Diagnostic> GetDiagnostics(SyntaxTree[] trees)
        {
            ImmutableArray<Diagnostic>.Builder? result = null;
            for (var i = 0; i < _treeIndices.Length; i++)
            {
                var index = _treeIndices[i];
                if (index < 0 || index >= trees.Length)
                    continue;

                var diagnostic = _diagnostics[i];
                var tree = trees[index];
                var location = diagnostic.Location;
                if (ReferenceEquals(tree, location.SourceTree) || location.SourceSpan.End > tree.Length)
                    continue;

                result ??= _diagnostics.ToBuilder();
                result[i] = new Diagnostic(diagnostic.Descriptor, tree.GetLocation(location.SourceSpan),
                    diagnostic.GetMessageArgs(), diagnostic.Severity, diagnostic.IsSuppressed, diagnostic.Properties);
            }

            return result is null ? _diagnostics : result.MoveToImmutable();
        }
    }
}
