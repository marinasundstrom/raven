using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis.Macros;

internal static class LocalMacroDiagnostics
{
    private static readonly DiagnosticDescriptor s_dependencyCycle = DiagnosticDescriptor.Create(
        "RAVM003",
        "Local macro dependency cycle",
        "Local macro implementations are compiled before consumer declarations.",
        string.Empty,
        "Local macro code cannot reference consumer declaration '{0}' because consumer binding depends on local macro activation. Move the dependency into the local macro partition or a referenced assembly.",
        "Macros",
        DiagnosticSeverity.Error);

    private readonly record struct DiagnosticSite(SyntaxTree Tree, TextSpan Span);

    internal static ImmutableArray<Diagnostic> RewriteDependencyCycles(SyntaxTree[] authoredTrees,
        ImmutableArray<Diagnostic> diagnostics, IEnumerable<Diagnostic> probe)
    {
        if (diagnostics.IsDefaultOrEmpty)
            return diagnostics;

        var missingName = CompilerDiagnostics.TheNameDoesNotExistInTheCurrentContext.Id;
        HashSet<DiagnosticSite>? unresolved = null;
        ImmutableArray<Diagnostic>.Builder? result = null;
        for (var i = 0; i < diagnostics.Length; i++)
        {
            var diagnostic = diagnostics[i];
            if (diagnostic.Id != missingName || diagnostic.Location.SourceTree is not { } tree ||
                !authoredTrees.Contains(tree))
                continue;

            // Only authored locations can be compared with the combined compilation.
            if (unresolved is null)
            {
                unresolved = [];
                foreach (var other in probe)
                {
                    if (other.Id == missingName && other.Location.SourceTree is { } source)
                        unresolved.Add(new DiagnosticSite(source, other.Location.SourceSpan));
                }
            }

            if (unresolved.Contains(new DiagnosticSite(tree, diagnostic.Location.SourceSpan)))
                continue;

            result ??= diagnostics.ToBuilder();
            result[i] = Diagnostic.Create(s_dependencyCycle, diagnostic.Location, diagnostic.GetMessageArgs());
        }

        return result is null ? diagnostics : result.MoveToImmutable();
    }

    internal static ImmutableArray<Diagnostic> Combine(ImmutableArray<Diagnostic> authored,
        ImmutableArray<Diagnostic> emitted, SyntaxTree[] authoredTrees, SyntaxTree[] loweredTrees)
    {
        if (authored.IsDefaultOrEmpty)
            return emitted;
        if (emitted.IsDefaultOrEmpty)
            return authored;

        ImmutableArray<Diagnostic>.Builder? result = null;
        foreach (var diagnostic in emitted)
        {
            var source = diagnostic.Location.SourceTree;
            var index = source is null ? -1 : Array.IndexOf(loweredTrees, source);
            var original = index >= 0 && index < authoredTrees.Length ? authoredTrees[index] : source;
            if (AlreadyReported(authored, diagnostic, original))
                continue;

            result ??= authored.ToBuilder();
            result.Add(diagnostic);
        }

        return result is null ? authored : result.ToImmutable();
    }

    private static bool AlreadyReported(ImmutableArray<Diagnostic> authored, Diagnostic emitted, SyntaxTree? original)
    {
        foreach (var diagnostic in authored)
        {
            if (!ReferenceEquals(diagnostic.Location.SourceTree, original) ||
                diagnostic.Descriptor != emitted.Descriptor || diagnostic.Severity != emitted.Severity)
                continue;

            // Within one projection we also know the exact coordinates.
            if (ReferenceEquals(original, emitted.Location.SourceTree) && !diagnostic.Location.Equals(emitted.Location))
                continue;

            if (diagnostic.GetMessageArgs().SequenceEqual(emitted.GetMessageArgs()))
                return true;
        }

        return false;
    }
}
