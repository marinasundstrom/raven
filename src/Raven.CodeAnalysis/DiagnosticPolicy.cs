using System.Collections.Concurrent;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;
using System.Threading;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal static class DiagnosticPolicy
{
    internal static ImmutableArray<Diagnostic> CollectSyntax(
        SyntaxTree syntaxTree,
        CompilationOptions? settings,
        CompilationWithAnalyzersOptions? analyzerOptions,
        CancellationToken cancellationToken,
        ConcurrentDictionary<SyntaxTree, SourceDiagnosticSuppressionMap>? maps = null)
    {
        cancellationToken.ThrowIfCancellationRequested();

        List<Diagnostic>? diagnostics = null;
        var reportSuppressed = analyzerOptions?.ReportSuppressedDiagnostics ?? false;
        foreach (var diagnostic in syntaxTree.GetDiagnostics(cancellationToken))
        {
            cancellationToken.ThrowIfCancellationRequested();
            settings ??= new CompilationOptions();
            maps ??= new();
            if (Apply(diagnostic, settings, reportSuppressed, maps) is { } mapped)
                (diagnostics ??= []).Add(mapped);
        }

        return diagnostics is null
            ? []
            : diagnostics.OrderBy(static diagnostic => diagnostic, DiagnosticComparer.Instance).ToImmutableArray();
    }

    internal static Diagnostic? Apply(
        Diagnostic diagnostic,
        CompilationOptions settings,
        bool reportSuppressedDiagnostics,
        ConcurrentDictionary<SyntaxTree, SourceDiagnosticSuppressionMap> maps)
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
            var map = maps.GetOrAdd(sourceTree, static tree => SourceDiagnosticSuppressionMap.Create(tree));
            if (map.IsSuppressed(mapped))
                return reportSuppressedDiagnostics ? mapped.WithSuppression(true) : null;
        }

        return mapped;
    }
}
