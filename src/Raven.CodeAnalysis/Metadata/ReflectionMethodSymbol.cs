using System.Reflection;

namespace Raven.CodeAnalysis.Metadata;

// Reflection identity remains owned by the CLR metadata importer.
internal interface ReflectionMethodSymbol
{
    MethodBase ReflectionMethodBase { get; }
}
