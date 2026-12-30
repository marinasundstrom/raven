using System.IO;
using System.Reflection;

using Raven.CodeAnalysis.CodeGen;
using Raven.CodeAnalysis.Metadata;

namespace Raven.CodeAnalysis.Targets;

internal sealed class DotNetCompilationEmissionServices(Compilation compilation) : DotNetEmissionServices
{
    public bool UsesStructuralTuples => compilation.UsesStructuralTuples;
    public bool UsesSourceObjectRoot => compilation.UsesSourceObjectRoot;
    public bool HasSemanticReferences => compilation.References.Any(reference => reference is ISemanticMetadataReference);

    // Metadata selection owns the identity, never the host's runtime assembly.
    public AssemblyName? SelectedCoreIdentity => compilation.Options.TargetCoreAssemblyName is null &&
        !compilation.Options.UsesDiscoveredTargetCore ? null : compilation.CoreAssembly.GetName();

    public void EmitArtifact(Stream output, Stream? debugOutput, EmitOptions? options)
        => new CodeGenerator(compilation, options).Emit(output, debugOutput);
}
