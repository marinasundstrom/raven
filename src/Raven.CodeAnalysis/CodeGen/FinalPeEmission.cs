using Mono.Cecil;

using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.CodeGen;

internal static class FinalPeEmission
{
    internal static void Write(Compilation compilation, EmitOptions? options,
        IReadOnlyDictionary<string, MetadataMethodProxy> methods, IReadOnlyDictionary<string, FieldSymbol> fields,
        bool restoreArrayAccessors, Stream input, Stream output, Stream? pdbInput, Stream? pdbOutput)
    {
        using var resolver = new CompilationReferenceAssemblyResolver(
            compilation.References.OfType<PortableExecutableReference>());
        var targets = resolver.TargetReferences;
        var unit = compilation.Options.RuntimeUnitContract;
        if (options?.TargetCoreLibraryIdentity is { } identity)
        {
            AssemblyReferenceNormalizer.RetargetCoreLibraryReference(input, output,
                CompilationReferenceAssemblyResolver.CreateReference(identity), resolver, targets,
                methods, pdbInput, pdbOutput, fields, unit, restoreArrayAccessors);
            return;
        }

        AssemblyReferenceNormalizer.NormalizeCoreLibReference(input, output, resolver, targets,
            methods, pdbInput, pdbOutput, fields, unit, metadataName =>
            {
                var owner = compilation.GetTypeByMetadataName(metadataName)?.ContainingAssembly;
                return owner is not null && targets.TryGetValue(owner.Name, out var reference) ? reference : null;
            }, restoreArrayAccessors);
    }
}
