using System.Collections.Generic;

namespace Raven.CodeAnalysis.Metadata;

internal interface ReflectionModuleTypeProvider : ReflectionNamedTypeProvider, ReflectionNamespaceTypeProvider
{
    IEnumerable<AssemblySymbol> ReferencedAssemblySymbols { get; }
}
