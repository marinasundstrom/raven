using System;
using System.Collections.Immutable;
using System.Diagnostics;
using System.Linq;
using System.Threading;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

public partial class SemanticModel
{
    private readonly object _diagnosticsCollectionGate = new();

    public IImmutableList<Diagnostic> GetDiagnostics(CancellationToken cancellationToken = default)
        => GetDiagnosticsCore(requireCompleteDeclarations: true, cancellationToken);

    internal IImmutableList<Diagnostic> GetDocumentDiagnostics(CancellationToken cancellationToken = default)
        => GetDiagnosticsCore(requireCompleteDeclarations: false, cancellationToken);

    private IImmutableList<Diagnostic> GetDiagnosticsCore(bool requireCompleteDeclarations, CancellationToken cancellationToken)
    {
        using var semanticAccess = EnterSemanticAccess(cancellationToken);
        // Reentrant callers already hold semantic access and skip the cancellable wait.
        cancellationToken.ThrowIfCancellationRequested();
        InvalidateStaleFreestandingMacroExpansions();

        var cached = requireCompleteDeclarations ? _diagnostics : _documentDiagnostics;
        if (cached is not null)
            return cached;

        EnsureDiagnosticBindingCompleted(requireCompleteDeclarations, cancellationToken);
        // A recursive query on the collecting thread cannot observe a partial result.
        return (requireCompleteDeclarations ? _diagnostics : _documentDiagnostics) ?? ImmutableArray<Diagnostic>.Empty;
    }

    private void EnsureDiagnosticBindingCompleted(
        bool requireCompleteDeclarations = true,
        CancellationToken cancellationToken = default)
    {
        lock (_diagnosticsCollectionGate)
        {
            cancellationToken.ThrowIfCancellationRequested();

            if (requireCompleteDeclarations && _diagnostics is not null)
                return;

            if (!requireCompleteDeclarations && _documentDiagnostics is not null)
                return;

            var currentThreadId = Environment.CurrentManagedThreadId;
            if (_isCollectingDiagnostics && _diagnosticCollectionThreadId == currentThreadId)
                return;

            _isCollectingDiagnostics = true;
            _diagnosticCollectionThreadId = currentThreadId;
            var previousDiagnosticBindingCancellationToken = _diagnosticBindingCancellationToken;
            _diagnosticBindingCancellationToken = cancellationToken;

            try
            {
                var diagnosticInstrumentation = Compilation.PerformanceInstrumentation.DiagnosticBinding;
                diagnosticInstrumentation.RecordCall(requireCompleteDeclarations);
                cancellationToken.ThrowIfCancellationRequested();
                var root = SyntaxTree.GetRoot();
                using var sourceNamespaceLookupSuppression = requireCompleteDeclarations
                    ? null
                    : Compilation.SuppressSourceNamespaceLookupDeclarationCompletion();

                if (!requireCompleteDeclarations &&
                    CollectTransferredDocumentDiagnostics(root, cancellationToken) is { } transferredDiagnostics)
                {
                    _documentDiagnostics = transferredDiagnostics;
                    diagnosticInstrumentation.RecordTransferredDocumentHit();
                    return;
                }

                var phaseStart = Stopwatch.GetTimestamp();
                if (requireCompleteDeclarations)
                {
                    Compilation.EnsureSourceDeclarationsComplete();
                    EnsureDeclarations();
                }
                else
                {
                    // Document diagnostics should first use demand-driven source declaration
                    // lookup. Eagerly declaring every syntax tree here makes each edit pay a
                    // project-wide declaration cost even when the edited owner only references
                    // metadata or declarations already available from its own file.
                    if (!Compilation.IsSemanticDiagnosticTransferBlocked(SyntaxTree))
                        EnsureTopLevelFunctionDeclarations(root, ensureSourceDeclarations: false);

                    EnsureDeclarations();
                    EnsureMemberSignaturesDeclared();
                }

                diagnosticInstrumentation.RecordDeclarationTicks(Stopwatch.GetTimestamp() - phaseStart);

                var diagnostics = BindDiagnosticBodies(root, requireCompleteDeclarations, diagnosticInstrumentation, cancellationToken);
                if (requireCompleteDeclarations)
                    _diagnostics = diagnostics;
                else
                    _documentDiagnostics = diagnostics;

                phaseStart = Stopwatch.GetTimestamp();
                StoreSemanticDiagnosticDescriptors(root, diagnostics);
                diagnosticInstrumentation.RecordStoreDescriptorTicks(Stopwatch.GetTimestamp() - phaseStart);
            }
            finally
            {
                _diagnosticBindingCancellationToken = previousDiagnosticBindingCancellationToken;
                _isCollectingDiagnostics = false;
                _diagnosticCollectionThreadId = 0;
            }
        }
    }

    private IImmutableList<Diagnostic>? CollectTransferredDocumentDiagnostics(
        SyntaxNode root, CancellationToken cancellationToken)
    {
        if (Compilation.IsSemanticDiagnosticTransferBlocked(SyntaxTree))
            return null;

        var owners = DiagnosticOwners.GetOwners(root, IsRunnableFile(root));
        if (owners.Length == 0)
            return null;

        var builder = ImmutableArray.CreateBuilder<Diagnostic>();
        foreach (var owner in owners)
        {
            cancellationToken.ThrowIfCancellationRequested();

            if (Compilation.IsChangedExecutableOwner(owner))
                return null;

            if (!TryGetTransferredSemanticDiagnostics(owner, cancellationToken, out var ownerDiagnostics))
                return null;

            builder.AddRange(ownerDiagnostics);
        }

        if (_declarationsComplete)
            builder.AddRange(_declarationDiagnostics.AsEnumerable());

        return builder.Distinct().ToImmutableArray();
    }

    private bool TryGetTransferredSemanticDiagnostics(
        SyntaxNode owner,
        CancellationToken cancellationToken,
        out ImmutableArray<Diagnostic> diagnostics)
    {
        diagnostics = default;

        if (!Compilation.TryGetSemanticDiagnosticDescriptors(owner, out var descriptors))
            return false;

        diagnostics = DiagnosticOwners.Restore(owner, descriptors, cancellationToken);
        return true;
    }

    private void StoreSemanticDiagnosticDescriptors(SyntaxNode root, ImmutableArray<Diagnostic> diagnostics)
        => DiagnosticOwners.Store(root, IsRunnableFile(root), diagnostics, Compilation.StoreSemanticDiagnosticDescriptors);

    private bool IsRunnableFile(SyntaxNode root)
        => root is CompilationUnitSyntax unit && Compilation.HasRunnableFileScopeCode(unit);
}
