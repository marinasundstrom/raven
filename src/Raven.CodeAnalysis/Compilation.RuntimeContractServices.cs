using Raven.CodeAnalysis.Targets;

namespace Raven.CodeAnalysis;

public partial class Compilation : RuntimeContractServices
{
    string? RuntimeContractServices.GetSourceObjectRootError() => GetSourceObjectRootError();

    NamedTypeSymbol? RuntimeContractServices.ResolveRuntimeSelfType() => ResolveRuntimeSelfType();

    void RuntimeContractServices.EnsureSourceDeclarationsComplete() => EnsureSourceDeclarationsComplete();
}
