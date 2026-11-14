namespace Raven.CodeAnalysis.Metadata;

// Target adapters supply semantic references without routing them through reflection.
// This remains internal while the second provider establishes the contract.
internal interface ISemanticMetadataReference
{
    string? Validate(Compilation compilation);
    AssemblySymbol CreateAssemblySymbol(Compilation compilation);
}
