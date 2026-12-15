using Raven.CodeAnalysis.Targets;

namespace Raven.CodeAnalysis;

public partial class Compilation
{
    private static readonly DiagnosticDescriptor s_targetInitializationFailed = DiagnosticDescriptor.Create(
        "RAVT004", "Target initialization failed", "", "",
        "Cannot initialize compilation target: {0}", "compiler", DiagnosticSeverity.Error, true);

    private bool TryEnsureSetup(out Diagnostic? diagnostic)
    {
        diagnostic = GetSetupDiagnostic(BootstrapCompilationServices.Instance);
        return diagnostic is null;
    }

    private Diagnostic? GetSetupDiagnostic(CompilationEmissionServices services)
    {
        if (services.GetTargetOptionsDiagnostic(this) is { } diagnostic)
            return diagnostic;

        try
        {
            services.EnsureSetup(this);
            return null;
        }
        catch (TargetInitializationException exception)
        {
            // Failed setup is not marked complete or shared with another snapshot.
            // Do not suppress/downgrade this fatal error and continue with partial state.
            return Diagnostic.Create(s_targetInitializationFailed, Location.None, exception.Message);
        }
    }
}
