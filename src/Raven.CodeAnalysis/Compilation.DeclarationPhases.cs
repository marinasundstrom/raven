using System.Threading;

namespace Raven.CodeAnalysis;

internal interface SourceDeclarationModel
{
    void EnsureDeclarations();
    void EnsureSourceCoreNamespaceValuesDeclared();
    void EnsureMemberSignaturesDeclared();
    void EnsureCompilationUnitDeclarationBindersCreated();
    void CompleteSealedHierarchyDeclarations();
}

internal interface DeclarationPhaseServices
{
    void EnsureSetup();
    IEnumerable<SourceDeclarationModel> GetDeclarationModels();
    void SelectSourceObjectRoot();
    void EnsureDefaultConstructorsDeclared();
}

internal enum SourceDeclarationPhase
{
    Types,
    Signatures,
    Complete
}

public partial class Compilation
{
    internal void EnsureDeclarationPhase(DeclarationPhaseServices services, SourceDeclarationPhase phase)
    {
        using var access = EnterSourceDeclarationAccess(CancellationToken.None);
        services.EnsureSetup();

        if (HasDeclarationPhase(phase))
            return;

        var thread = Environment.CurrentManagedThreadId;
        if (_isDeclaringSourceTypes && _sourceDeclarationThreadId == thread)
            return;

        if (phase == SourceDeclarationPhase.Complete)
        {
            Options.PerformanceInstrumentation.Setup.RecordEnsureSourceDeclarationsCompleteCall();
            EnsureDeclarationPhase(services, SourceDeclarationPhase.Signatures);
        }
        else if (phase == SourceDeclarationPhase.Signatures)
        {
            Options.PerformanceInstrumentation.Setup.RecordEnsureSourceDeclarationsDeclaredCall();
        }

        lock (_declarationGate)
        {
            while (_isDeclaringSourceTypes && _sourceDeclarationThreadId != thread)
                Monitor.Wait(_declarationGate);

            if (HasDeclarationPhase(phase) || _isDeclaringSourceTypes)
                return;

            _isDeclaringSourceTypes = true;
            _sourceDeclarationThreadId = thread;
            try
            {
                var models = services.GetDeclarationModels();
                if (phase == SourceDeclarationPhase.Complete)
                {
                    foreach (var model in models)
                        model.EnsureCompilationUnitDeclarationBindersCreated();
                    foreach (var model in models)
                        model.CompleteSealedHierarchyDeclarations();

                    MarkSourceDeclarationsComplete();
                    return;
                }

                // Source-core values need every type shell and the selected Object root.
                foreach (var model in models)
                    model.EnsureDeclarations();
                services.SelectSourceObjectRoot();
                _sourceTypeDeclarationsDeclared = true;
                foreach (var model in models)
                    model.EnsureSourceCoreNamespaceValuesDeclared();

                if (phase == SourceDeclarationPhase.Signatures)
                {
                    foreach (var model in models)
                        model.EnsureMemberSignaturesDeclared();
                    services.EnsureDefaultConstructorsDeclared();
                    _sourceDeclarationsDeclared = true;
                }
            }
            finally
            {
                _sourceDeclarationThreadId = 0;
                _isDeclaringSourceTypes = false;
                Monitor.PulseAll(_declarationGate);
            }
        }
    }

    private bool HasDeclarationPhase(SourceDeclarationPhase phase) => phase switch
    {
        SourceDeclarationPhase.Types => _sourceTypeDeclarationsDeclared || _sourceDeclarationsDeclared,
        SourceDeclarationPhase.Signatures => _sourceDeclarationsDeclared,
        _ => SourceDeclarationsComplete
    };
}
