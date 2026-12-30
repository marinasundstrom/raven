using System.Collections.Concurrent;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;
using System.Runtime.CompilerServices;
using System.Threading;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal static class DiagnosticPolicy
{
    private static readonly CompilationOptions DefaultSettings = new();

    // Workspace syntax queries have no compilation cache. Only directives depend solely on the tree.
    private static readonly ConditionalWeakTable<SyntaxTree, SourceDiagnosticSuppressionMap> WorkspaceMaps = new();

    internal static ImmutableArray<Diagnostic> CollectSyntax(
        SyntaxTree syntaxTree,
        CompilationOptions? settings,
        CompilationWithAnalyzersOptions? analyzerOptions,
        CancellationToken cancellationToken,
        ConcurrentDictionary<SyntaxTree, SourceDiagnosticSuppressionMap>? maps = null)
    {
        cancellationToken.ThrowIfCancellationRequested();

        settings ??= DefaultSettings;
        Diagnostic? first = null;
        List<Diagnostic>? diagnostics = null;
        var reportSuppressed = analyzerOptions?.ReportSuppressedDiagnostics ?? false;
        foreach (var diagnostic in syntaxTree.GetDiagnostics(cancellationToken))
        {
            cancellationToken.ThrowIfCancellationRequested();
            if (Apply(diagnostic, settings, reportSuppressed, maps) is not { } mapped)
                continue;

            if (first is null)
                first = mapped;
            else
                (diagnostics ??= [first]).Add(mapped);
        }

        if (diagnostics is not null)
            return diagnostics.OrderBy(static diagnostic => diagnostic, DiagnosticComparer.Instance).ToImmutableArray();

        return first is null ? [] : [first];
    }

    internal static Diagnostic? Apply(
        Diagnostic diagnostic,
        CompilationOptions settings,
        bool reportSuppressedDiagnostics,
        ConcurrentDictionary<SyntaxTree, SourceDiagnosticSuppressionMap>? maps)
    {
        if (!settings.EnableSuggestions &&
            diagnostic.Properties.ContainsKey(Diagnostics.SuggestionsDiagnosticProperties.OriginalCodeKey) &&
            diagnostic.Properties.ContainsKey(Diagnostics.SuggestionsDiagnosticProperties.RewrittenCodeKey))
        {
            return null;
        }

        var options = settings.SpecificDiagnosticOptions;
        if (!options.TryGetValue(diagnostic.Id, out var report))
            options.TryGetValue("*", out report);

        if (report == ReportDiagnostic.Suppress ||
            (report == ReportDiagnostic.Default && !diagnostic.Descriptor.IsEnabledByDefault))
            return reportSuppressedDiagnostics ? diagnostic.WithSuppression(true) : null;

        var severity = report switch
        {
            ReportDiagnostic.Error => DiagnosticSeverity.Error,
            ReportDiagnostic.Warn => DiagnosticSeverity.Warning,
            ReportDiagnostic.Info => DiagnosticSeverity.Info,
            ReportDiagnostic.Hidden => DiagnosticSeverity.Hidden,
            _ => diagnostic.Severity
        };
        var mapped = severity == diagnostic.Severity ? diagnostic : diagnostic.WithSeverity(severity);

        // Source pragmas cannot suppress errors. Avoid scanning trivia for them.
        if (severity != DiagnosticSeverity.Error && mapped.Location.SourceTree is { } sourceTree)
        {
            var map = maps is null
                ? WorkspaceMaps.GetValue(sourceTree, static tree => SourceDiagnosticSuppressionMap.Create(tree))
                : maps.GetOrAdd(sourceTree, static tree => SourceDiagnosticSuppressionMap.Create(tree));
            if (map.IsSuppressed(mapped))
                return reportSuppressedDiagnostics ? mapped.WithSuppression(true) : null;
        }

        return mapped;
    }
}
