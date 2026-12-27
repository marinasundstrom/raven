namespace Raven.CodeAnalysis;

/// <summary>Selects the assembly and metadata name of the propagation interface.</summary>
public sealed record RuntimePropagationContract(string AssemblyName, string InterfaceTypeName)
{
    internal bool Matches(INamedTypeSymbol candidate)
    {
        if (candidate.ContainingAssembly?.Name != AssemblyName || candidate.ContainingType is not null)
            return false;
        var name = candidate.MetadataName;
        for (var scope = candidate.ContainingNamespace; scope is { IsGlobalNamespace: false }; scope = scope.ContainingNamespace)
            name = scope.Name + "." + name;
        return name == InterfaceTypeName;
    }
}
