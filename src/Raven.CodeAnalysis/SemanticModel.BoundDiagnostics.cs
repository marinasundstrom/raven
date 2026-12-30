using System;
using System.Collections.Concurrent;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;
using System.Threading;

using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis;

internal readonly record struct SemanticDiagnosticDescriptor(
    DiagnosticDescriptor Descriptor,
    int RelativeStart,
    int Length,
    DiagnosticSeverity Severity,
    bool IsSuppressed,
    ImmutableDictionary<string, string?> Properties,
    ImmutableArray<object?> MessageArgs);

internal static class DiagnosticOwners
{
    internal static SyntaxNode[] GetOwners(SyntaxNode root, bool runnableFile)
        => runnableFile ? [root] : root.DescendantNodesAndSelf().Where(IncrementalExecutableOwnerAnalyzer.IsExecutableOwnerNode).ToArray();

    internal static void Store(
        SyntaxNode root,
        bool runnableFile,
        ImmutableArray<Diagnostic> diagnostics,
        Action<SyntaxNode, ImmutableArray<SemanticDiagnosticDescriptor>> store)
    {
        var groups = new Dictionary<SyntaxNode, ImmutableArray<SemanticDiagnosticDescriptor>.Builder>();
        var tree = root.SyntaxTree;
        foreach (var diagnostic in diagnostics)
        {
            if (!ReferenceEquals(diagnostic.Location.SourceTree, tree))
                continue;

            var span = diagnostic.Location.SourceSpan;
            // A runnable file is rebound as one unit, including its nested functions.
            var owner = runnableFile ? root : root.FindNode(span, getInnermostNodeForTie: true)?
                .AncestorsAndSelf().FirstOrDefault(IncrementalExecutableOwnerAnalyzer.IsExecutableOwnerNode);
            if (owner is null)
                continue;

            if (!groups.TryGetValue(owner, out var group))
                groups.Add(owner, group = ImmutableArray.CreateBuilder<SemanticDiagnosticDescriptor>());

            group.Add(new SemanticDiagnosticDescriptor(
                diagnostic.Descriptor, span.Start - owner.Span.Start, span.Length,
                diagnostic.Severity, diagnostic.IsSuppressed, diagnostic.Properties,
                diagnostic.GetMessageArgs().ToImmutableArray()));
        }

        // An empty result is a cache hit as well.
        foreach (var owner in GetOwners(root, runnableFile))
            store(owner, groups.TryGetValue(owner, out var group) ? group.ToImmutable() : ImmutableArray<SemanticDiagnosticDescriptor>.Empty);
    }

    internal static ImmutableArray<Diagnostic> Restore(
        SyntaxNode owner, ImmutableArray<SemanticDiagnosticDescriptor> descriptors, CancellationToken cancellationToken)
    {
        if (descriptors.IsEmpty)
            return ImmutableArray<Diagnostic>.Empty;

        var builder = ImmutableArray.CreateBuilder<Diagnostic>(descriptors.Length);
        var start = owner.Span.Start;
        var tree = owner.SyntaxTree!;
        foreach (var descriptor in descriptors)
        {
            cancellationToken.ThrowIfCancellationRequested();
            var location = Location.Create(tree, new TextSpan(start + descriptor.RelativeStart, descriptor.Length));
            builder.Add(new Diagnostic(descriptor.Descriptor, location, descriptor.MessageArgs.ToArray(),
                descriptor.Severity, descriptor.IsSuppressed, descriptor.Properties));
        }

        return builder.MoveToImmutable();
    }
}

public partial class SemanticModel
{
    private readonly ConcurrentDictionary<SyntaxNode, ImmutableArray<Diagnostic>> _boundNodeDiagnostics = new();

    internal void StoreBoundDiagnostics(SyntaxNode node, ImmutableArray<Diagnostic> diagnostics)
        => _boundNodeDiagnostics[node] = diagnostics;

    internal bool TryGetCachedBoundDiagnostics(SyntaxNode node, out ImmutableArray<Diagnostic> diagnostics)
        => _boundNodeDiagnostics.TryGetValue(node, out diagnostics);

    internal void ClearBoundDiagnostics(TextSpan span)
    {
        foreach (var entry in _boundNodeDiagnostics)
        {
            var node = entry.Key;
            if (ReferenceEquals(node.SyntaxTree, SyntaxTree) && node.Span.IntersectsWith(span))
                _boundNodeDiagnostics.TryRemove(entry);
        }
    }

    internal void RemoveBoundDiagnostics(SyntaxNode node) => _boundNodeDiagnostics.TryRemove(node, out _);
}
