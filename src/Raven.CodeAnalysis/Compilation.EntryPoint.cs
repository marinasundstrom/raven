using System.Collections.Immutable;
using System.Threading;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

public partial class Compilation
{
    private readonly object _entryPointGate = new();
    private bool _entryPointComputed;
    private MethodSymbol? _entryPoint;
    private ImmutableArray<Diagnostic> _entryPointDiagnostics = ImmutableArray<Diagnostic>.Empty;

    public MethodSymbol? GetEntryPoint(CancellationToken cancellationToken = default)
    {
        EnsureEntryPointComputed(cancellationToken);
        return _entryPoint;
    }

    internal ImmutableArray<Diagnostic> GetEntryPointDiagnostics(CancellationToken cancellationToken = default)
    {
        EnsureEntryPointComputed(cancellationToken);
        return _entryPointDiagnostics;
    }

    internal bool IsEntryPointCandidate(MethodSymbol method)
        => IsEntryPointCandidate(this, method);

    private void EnsureEntryPointComputed(CancellationToken cancellationToken)
    {
        cancellationToken.ThrowIfCancellationRequested();
        if (Volatile.Read(ref _entryPointComputed))
            return;

        EnsureSetup();
        EnsureSourceDeclarationsComplete();
        lock (_entryPointGate)
        {
            cancellationToken.ThrowIfCancellationRequested();
            if (_entryPointComputed)
                return;

            EnsureSemanticModelsCreated();
            foreach (var model in _semanticModels.SourceModels)
            {
                cancellationToken.ThrowIfCancellationRequested();
                model.EnsureTopLevelFunctionDeclarations(model.SyntaxTree.GetRoot(cancellationToken));
            }

            var entryPoint = ResolveEntryPointCore(this, SourceGlobalNamespace.GetAllMembersRecursive(),
                out var diagnostics, cancellationToken);
            _entryPoint = entryPoint;
            _entryPointDiagnostics = diagnostics;
            Volatile.Write(ref _entryPointComputed, true);
        }
    }
}
