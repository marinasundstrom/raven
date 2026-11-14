using System.IO;
using System.Reflection;

namespace Raven.CodeAnalysis.Targets;

// Compilation supplies validated semantic facts and creates generator state per
// artifact. The .NET emitter owns compatibility checks and option selection.
internal interface DotNetEmissionServices
{
    bool UsesStructuralTuples { get; }
    bool UsesSourceObjectRoot { get; }
    bool HasSemanticReferences { get; }
    AssemblyName? SelectedCoreIdentity { get; }
    void EmitArtifact(Stream output, Stream? debugOutput, EmitOptions? options);
}
