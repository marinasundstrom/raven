using System;
using System.Runtime.CompilerServices;
using System.Threading;
using System.Threading.Tasks;

namespace Raven.CodeAnalysis;

public partial class SemanticModel
{
    private readonly SemaphoreSlim _semanticAccessGate = new(1, 1);
    // Null removes inactive entries from the execution context; zero would retain
    // one key per visited model and amplify the cost of every later update.
    private readonly AsyncLocal<int?> _semanticAccessDepth = new();
    // Public semantic APIs are allowed to run while diagnostics are being collected,
    // but they must keep using non-reporting binding. Diagnostic traversal is the
    // only path that should add binder diagnostics during a diagnostics pass.
    private readonly AsyncLocal<int?> _semanticQueryBindingDepth = new();
    private bool _isCollectingDiagnostics;
    private int _diagnosticCollectionThreadId;
    private CancellationToken _diagnosticBindingCancellationToken;

    internal bool IsCollectingDiagnostics => _isCollectingDiagnostics;

    private bool IsInSemanticQueryBinding => _semanticQueryBindingDepth.Value > 0;

    internal bool IsCollectingBindingDiagnosticsForCurrentFlow =>
        _isCollectingDiagnostics && !IsInSemanticQueryBinding;

    private bool HasSemanticAccessForCurrentFlow =>
        _semanticAccessDepth.Value > 0 ||
        (_isCollectingDiagnostics && _diagnosticCollectionThreadId == Environment.CurrentManagedThreadId);

    private static bool RequiresSemanticAccessGate
    {
        get
        {
#if NET11_0_OR_GREATER
            return RuntimeFeature.IsMultithreadingSupported;
#else
            return true;
#endif
        }
    }

    internal void ThrowIfDiagnosticBindingCancellationRequested()
        => _diagnosticBindingCancellationToken.ThrowIfCancellationRequested();

    internal async ValueTask<IDisposable> EnterSemanticAccessAsync(CancellationToken cancellationToken)
    {
        if (HasSemanticAccessForCurrentFlow)
            return SemanticAccessLease.Empty;

        if (!RequiresSemanticAccessGate)
        {
            cancellationToken.ThrowIfCancellationRequested();
            return SemanticAccessLease.Empty;
        }

        var declarationAccess = await Compilation.EnterSourceDeclarationAccessAsync(cancellationToken).ConfigureAwait(false);
        try
        {
            await _semanticAccessGate.WaitAsync(cancellationToken).ConfigureAwait(false);
        }
        catch
        {
            declarationAccess?.Dispose();
            throw;
        }
        // AsyncLocal changes made here do not flow back into the awaiting caller.
        // The caller establishes ambient access in its own execution context.
        return new SemanticAccessLease(this, releaseDepth: false, releaseGate: true, declarationAccess);
    }

    internal IDisposable EnterSemanticAccess(CancellationToken cancellationToken)
    {
        if (HasSemanticAccessForCurrentFlow)
            return SemanticAccessLease.Empty;

        if (!RequiresSemanticAccessGate)
        {
            cancellationToken.ThrowIfCancellationRequested();
            _semanticAccessDepth.Value = (_semanticAccessDepth.Value ?? 0) + 1;
            return new SemanticAccessLease(this, releaseDepth: true, releaseGate: false);
        }

        var declarationAccess = Compilation.EnterSourceDeclarationAccess(cancellationToken);
        try
        {
            _semanticAccessGate.Wait(cancellationToken);
        }
        catch
        {
            declarationAccess?.Dispose();
            throw;
        }
        _semanticAccessDepth.Value = (_semanticAccessDepth.Value ?? 0) + 1;
        return new SemanticAccessLease(this, releaseDepth: true, releaseGate: true, declarationAccess);
    }

    internal async ValueTask<IDisposable?> TryEnterSemanticAccessAsync(CancellationToken cancellationToken)
    {
        if (HasSemanticAccessForCurrentFlow)
            return SemanticAccessLease.Empty;

        if (!RequiresSemanticAccessGate)
        {
            cancellationToken.ThrowIfCancellationRequested();
            return SemanticAccessLease.Empty;
        }

        var declarationAccess = await Compilation.EnterSourceDeclarationAccessAsync(cancellationToken, tryEnter: true).ConfigureAwait(false);
        if (declarationAccess is null)
            return null;
        try
        {
            if (await _semanticAccessGate.WaitAsync(0, cancellationToken).ConfigureAwait(false))
                return new SemanticAccessLease(this, releaseDepth: false, releaseGate: true, declarationAccess);
        }
        catch
        {
            declarationAccess.Dispose();
            throw;
        }
        declarationAccess.Dispose();
        return null;
    }

    internal IDisposable? TryEnterSemanticAccess(CancellationToken cancellationToken)
    {
        if (HasSemanticAccessForCurrentFlow)
            return SemanticAccessLease.Empty;

        if (!RequiresSemanticAccessGate)
        {
            cancellationToken.ThrowIfCancellationRequested();
            _semanticAccessDepth.Value = (_semanticAccessDepth.Value ?? 0) + 1;
            return new SemanticAccessLease(this, releaseDepth: true, releaseGate: false);
        }

        var declarationAccess = Compilation.EnterSourceDeclarationAccess(cancellationToken, tryEnter: true);
        if (declarationAccess is null)
            return null;
        try
        {
            if (_semanticAccessGate.Wait(0, cancellationToken))
            {
                _semanticAccessDepth.Value = (_semanticAccessDepth.Value ?? 0) + 1;
                return new SemanticAccessLease(this, releaseDepth: true, releaseGate: true, declarationAccess);
            }
        }
        catch
        {
            declarationAccess.Dispose();
            throw;
        }
        declarationAccess.Dispose();
        return null;
    }

    internal IDisposable EnterAmbientSemanticAccess()
    {
        _semanticAccessDepth.Value = (_semanticAccessDepth.Value ?? 0) + 1;
        return new SemanticAccessLease(this, releaseDepth: true, releaseGate: false,
            Compilation.EnterAmbientSourceDeclarationAccess());
    }

    private sealed class SemanticAccessLease : IDisposable
    {
        internal static readonly IDisposable Empty = new SemanticAccessLease(null, false, false);

        private SemanticModel? _semanticModel;
        private readonly bool _releaseDepth;
        private readonly bool _releaseGate;
        private readonly IDisposable? _declarationAccess;

        public SemanticAccessLease(SemanticModel? semanticModel, bool releaseDepth, bool releaseGate, IDisposable? declarationAccess = null)
        {
            _semanticModel = semanticModel;
            _releaseDepth = releaseDepth;
            _releaseGate = releaseGate;
            _declarationAccess = declarationAccess;
        }

        public void Dispose()
        {
            var semanticModel = Interlocked.Exchange(ref _semanticModel, null);
            if (semanticModel is null)
                return;

            if (_releaseDepth)
            {
                var depth = semanticModel._semanticAccessDepth.Value ?? 0;
                semanticModel._semanticAccessDepth.Value = depth > 1 ? depth - 1 : null;
            }

            if (_releaseGate)
                semanticModel._semanticAccessGate.Release();
            _declarationAccess?.Dispose();
        }
    }

    private SemanticQueryBindingLease EnterSemanticQueryBinding()
    {
        _semanticQueryBindingDepth.Value = (_semanticQueryBindingDepth.Value ?? 0) + 1;
        return new SemanticQueryBindingLease(this);
    }

    private sealed class SemanticQueryBindingLease : IDisposable
    {
        private SemanticModel? _semanticModel;

        public SemanticQueryBindingLease(SemanticModel semanticModel)
        {
            _semanticModel = semanticModel;
        }

        public void Dispose()
        {
            var semanticModel = Interlocked.Exchange(ref _semanticModel, null);
            if (semanticModel is null)
                return;

            var depth = semanticModel._semanticQueryBindingDepth.Value ?? 0;
            semanticModel._semanticQueryBindingDepth.Value = depth > 1 ? depth - 1 : null;
        }
    }
}
