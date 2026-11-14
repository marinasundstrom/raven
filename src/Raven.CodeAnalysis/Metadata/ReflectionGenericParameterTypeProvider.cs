using System.Reflection;

namespace Raven.CodeAnalysis.Metadata;

// Contextual resolution for constraints on imported generic parameters.
internal interface ReflectionGenericParameterTypeProvider : ReflectionAttributeTypeProvider
{
    TypeSymbol? ResolveType(Type type, MethodBase? methodContext);
}
