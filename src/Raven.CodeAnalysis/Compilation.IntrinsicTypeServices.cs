namespace Raven.CodeAnalysis;

public partial class Compilation : TypeConstructionServices
{
    RuntimeUnitContract? IntrinsicTypeServices.RuntimeUnitContract => Options.RuntimeUnitContract;

    NamedTypeSymbol? IntrinsicTypeServices.ResolveRuntimeUnitType() => ResolveRuntimeUnitType();
}
