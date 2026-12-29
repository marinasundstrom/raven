namespace Raven.CodeAnalysis;

public partial class Compilation
{
    internal NamedTypeSymbol NeverType
    {
        get
        {
            var runtime = _target.RuntimeContract;
            var name = runtime.GetSpecialTypeMetadataName(SpecialType.Never);
            var owner = runtime.NeverAssemblyName;
            return (AssemblyName == owner ? GetTypeByMetadataName(name) : GetTypeByMetadataName(name, owner))
                ?? (NamedTypeSymbol)ErrorTypeSymbol;
        }
    }
}
