using System.Collections.Immutable;
using System.Linq;
using System.Threading;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

public partial class Compilation
{
    private readonly object _entryPointGate = new();
    private volatile bool _entryPointComputed;
    private MethodSymbol? _entryPoint;
    private ImmutableArray<Diagnostic> _entryPointDiagnostics = ImmutableArray<Diagnostic>.Empty;

    public MethodSymbol? GetEntryPoint(CancellationToken cancellationToken = default)
    {
        EnsureEntryPointComputed();
        return _entryPoint;
    }

    internal ImmutableArray<Diagnostic> GetEntryPointDiagnostics(CancellationToken cancellationToken = default)
    {
        EnsureEntryPointComputed();
        return _entryPointDiagnostics;
    }

    internal bool IsEntryPointCandidate(MethodSymbol method)
        => IsEntryPointCandidate(this, method);

    private void EnsureEntryPointComputed()
    {
        EnsureSetup();
        EnsureSourceDeclarationsComplete();

        if (_entryPointComputed)
            return;

        lock (_entryPointGate)
        {
            if (_entryPointComputed)
                return;

            EnsureSemanticModelsCreated();
            foreach (var model in _semanticModels.Values.ToArray())
            {
                if (model.SyntaxTree.GetRoot() is CompilationUnitSyntax compilationUnit)
                    model.EnsureTopLevelFunctionDeclarations(compilationUnit);
            }

            _entryPoint = ResolveEntryPoint(this, SourceGlobalNamespace.GetAllMembersRecursive(), out _entryPointDiagnostics);
            _entryPointComputed = true;
        }
    }
}
