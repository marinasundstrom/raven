namespace Raven.CodeAnalysis;

public partial class Compilation : IntrinsicTypeServices
{
    RuntimeUnitContract? IntrinsicTypeServices.RuntimeUnitContract => Options.RuntimeUnitContract;

    NamedTypeSymbol? IntrinsicTypeServices.ResolveRuntimeUnitType() => ResolveRuntimeUnitType();
}
