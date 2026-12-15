using Raven.CodeAnalysis.Metadata;
using Raven.CodeAnalysis.Targets;

namespace Raven.CodeAnalysis;

public partial class Compilation : CompilationTargetServices
{
    void CompilationTargetServices.EnsureSetup() => EnsureSetup();

    Compilation CompilationTargetServices.Owner => this;

    ReflectionTypeServices CompilationTargetServices.ReflectionServices => this;

    RuntimeContractServices CompilationTargetServices.RuntimeServices => this;

    DotNetEmissionServices CompilationTargetServices.CreateEmissionServices()
        => new DotNetCompilationEmissionServices(this);
}
