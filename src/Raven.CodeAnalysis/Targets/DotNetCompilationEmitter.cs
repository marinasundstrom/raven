using System.IO;

namespace Raven.CodeAnalysis.Targets;

internal sealed class DotNetCompilationEmitter(DotNetEmissionServices services) : ICompilationEmitter
{
    public EmitResult Emit(Stream output, Stream? debugOutput, EmitOptions? options)
    {
        if (services.UsesStructuralTuples)
            return new EmitResult(false, [TargetDiagnostics.InvalidConfiguration("structural tuple binding requires a native tuple emission backend")!]);
        if (services.UsesSourceObjectRoot)
            return new EmitResult(false, [TargetDiagnostics.InvalidConfiguration("source Object root emission requires native root authoring support")!]);
        if (services.HasSemanticReferences)
            return new EmitResult(false, [TargetDiagnostics.InvalidConfiguration("non-CLI semantic references require a compatible target emission backend")!]);

        if (ResolveEmitOptions(options, out var effectiveOptions) is { } diagnostic)
            return new EmitResult(false, [diagnostic]);

        services.EmitArtifact(output, debugOutput, effectiveOptions);
        return new EmitResult(true, []);
    }

    private Diagnostic? ResolveEmitOptions(EmitOptions? requested, out EmitOptions? effective)
    {
        effective = requested;
        // The selected metadata core supplies the emitted identity, not the host.
        if (services.SelectedCoreIdentity is not { } identity)
            return null;
        if (requested?.TargetCoreLibraryIdentity is { } explicitIdentity && explicitIdentity.FullName != identity.FullName)
            return TargetDiagnostics.InvalidConfiguration("explicit emission options conflict with the project's target core identity");

        effective = (requested ?? new EmitOptions()).WithTargetCoreLibraryIdentity(identity);
        return null;
    }
}
