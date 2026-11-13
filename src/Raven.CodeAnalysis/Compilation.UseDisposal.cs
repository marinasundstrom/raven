namespace Raven.CodeAnalysis;

public partial class Compilation : UseDisposalServices
{
    RuntimeDisposalContract? UseDisposalServices.DisposalContract => Options.RuntimeDisposalContract;

    NamedTypeSymbol? UseDisposalServices.GetDisposalType(string metadataName, string? assemblyName)
        => assemblyName is null
            ? GetTypeByMetadataName(metadataName)
            : Assembly.Name == assemblyName
                ? Assembly.GetTypeByMetadataName(metadataName)
                : GetTypeByMetadataName(metadataName, assemblyName);
}
