using Raven.CodeAnalysis.Metadata;

namespace Raven.CodeAnalysis.Symbols;

internal partial class PEMethodSymbol
{
    bool IMethodOverloadPriority.TryGetOverloadResolutionPriority(out int priority)
        => PEOverloadPriority.TryRead(ReflectionMethodBase, out priority);
}
