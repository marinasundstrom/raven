using System.Collections.Generic;

using Raven.CodeAnalysis.Metadata;

namespace Raven.CodeAnalysis.Targets;

// Per-compilation composition inputs. Keep semantic provider identity intact;
// target policy consumes explicit services rather than concrete compiler internals.
internal interface CompilationTargetServices
{
    void EnsureSetup();
    Compilation Owner { get; }
    CompilationOptions Options { get; }
    IEnumerable<MetadataReference> References { get; }
    ReflectionTypeServices ReflectionServices { get; }
    RuntimeContractServices RuntimeServices { get; }
    DotNetEmissionServices CreateEmissionServices();
}
