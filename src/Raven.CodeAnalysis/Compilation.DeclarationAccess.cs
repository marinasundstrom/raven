using System;
using System.Runtime.CompilerServices;
using System.Threading;
using System.Threading.Tasks;

namespace Raven.CodeAnalysis;

public partial class Compilation
{
    private readonly SemaphoreSlim _sourceDeclarationAccessGate = new(1, 1);
    // Remove the ambient entry when the outermost scope exits.
    private readonly AsyncLocal<int?> _sourceDeclarationAccessDepth = new();
    private SourceDeclarationAccessLease? _activeSourceDeclarationAccessLease;

    internal void MarkSourceDeclarationsComplete()
    {
        _sourceDeclarationsComplete = true;
        // Wake queued requests before the initiating document finishes binding.
        _activeSourceDeclarationAccessLease?.ReleaseGate();
    }

    private bool CanSkipDeclarationGate(CancellationToken cancellationToken)
    {
#if NET11_0_OR_GREATER
        // Browser workers without threads cannot use synchronous semaphore waits,
        // even when the semaphore is available. No cross-thread exclusion is needed.
        if (!RuntimeFeature.IsMultithreadingSupported)
        {
            cancellationToken.ThrowIfCancellationRequested();
            return true;
        }
#endif
        return _sourceDeclarationsComplete || _sourceDeclarationAccessDepth.Value > 0;
    }

    // Before shared declarations are complete, binding one tree can expand macros
    // in another. Acquire this lease before any document semantic lease so those
    // two paths cannot take the declaration and document locks in opposite orders.
    internal IDisposable? EnterSourceDeclarationAccess(CancellationToken cancellationToken, bool tryEnter = false)
    {
        if (CanSkipDeclarationGate(cancellationToken))
            return SourceDeclarationAccessLease.Empty;

        if (tryEnter)
        {
            if (!_sourceDeclarationAccessGate.Wait(0, cancellationToken))
                return null;
        }
        else
        {
            _sourceDeclarationAccessGate.Wait(cancellationToken);
        }

        return CreateDeclarationLease(enterAmbient: true);
    }

    internal async ValueTask<IDisposable?> EnterSourceDeclarationAccessAsync(CancellationToken cancellationToken, bool tryEnter = false)
    {
        if (CanSkipDeclarationGate(cancellationToken))
            return SourceDeclarationAccessLease.Empty;

        if (tryEnter)
        {
            if (!await _sourceDeclarationAccessGate.WaitAsync(0, cancellationToken).ConfigureAwait(false))
                return null;
        }
        else
        {
            await _sourceDeclarationAccessGate.WaitAsync(cancellationToken).ConfigureAwait(false);
        }

        // The caller establishes ownership in its own execution context.
        return CreateDeclarationLease(enterAmbient: false);
    }

    private IDisposable CreateDeclarationLease(bool enterAmbient)
    {
        if (_sourceDeclarationsComplete)
        {
            _sourceDeclarationAccessGate.Release();
            return SourceDeclarationAccessLease.Empty;
        }

        if (enterAmbient)
            _sourceDeclarationAccessDepth.Value = 1;

        var lease = new SourceDeclarationAccessLease(this, releaseDepth: enterAmbient, releaseGate: true);
        _activeSourceDeclarationAccessLease = lease;
        return lease;
    }

    internal IDisposable EnterAmbientSourceDeclarationAccess()
    {
        _sourceDeclarationAccessDepth.Value = (_sourceDeclarationAccessDepth.Value ?? 0) + 1;
        return new SourceDeclarationAccessLease(this, releaseDepth: true, releaseGate: false);
    }

    private sealed class SourceDeclarationAccessLease(Compilation? compilation, bool releaseDepth, bool releaseGate) : IDisposable
    {
        public static readonly IDisposable Empty = new SourceDeclarationAccessLease(null, false, false);
        private Compilation? _compilation = compilation;
        private int _releaseGate = releaseGate ? 1 : 0;

        public void ReleaseGate()
        {
            if (Volatile.Read(ref _compilation) is { } owner)
                ReleaseGate(owner);
        }

        private void ReleaseGate(Compilation owner)
        {
            if (Interlocked.Exchange(ref _releaseGate, 0) == 0)
                return;
            Interlocked.CompareExchange(ref owner._activeSourceDeclarationAccessLease, null, this);
            owner._sourceDeclarationAccessGate.Release();
        }

        public void Dispose()
        {
            var owner = Interlocked.Exchange(ref _compilation, null);
            if (owner is null)
                return;
            if (releaseDepth)
            {
                var depth = owner._sourceDeclarationAccessDepth.Value ?? 0;
                owner._sourceDeclarationAccessDepth.Value = depth > 1 ? depth - 1 : null;
            }

            ReleaseGate(owner);
        }
    }
}
