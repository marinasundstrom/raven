namespace Raven.CodeAnalysis.Metadata;

internal sealed class CompositeSemanticDataLoader(Compilation compilation, ISemanticDataLoader cli) : ISemanticDataLoader
{
    public AssemblySymbol? LoadReference(MetadataReference reference)
        => reference is ISemanticMetadataReference semantic
            ? semantic.CreateAssemblySymbol(compilation)
            : cli.LoadReference(reference);
}
