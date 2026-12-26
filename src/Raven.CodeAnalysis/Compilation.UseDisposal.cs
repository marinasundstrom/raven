namespace Raven.CodeAnalysis;

public partial class Compilation : UseLoweringServices
{
    RuntimeDisposalContract? UseDisposalServices.DisposalContract => Options.RuntimeDisposalContract;

    NamedTypeSymbol? UseDisposalServices.GetDisposalType(string metadataName, string? assemblyName)
    {
        if (assemblyName is null)
            return GetTypeByMetadataName(metadataName);

        var assembly = Assembly;
        return assembly.Name == assemblyName
            ? assembly.GetTypeByMetadataName(metadataName)
            : GetTypeByMetadataName(metadataName, assemblyName);
    }
}
