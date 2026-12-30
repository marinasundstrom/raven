using System.Reflection;

namespace Raven.CodeAnalysis.Metadata;

internal interface ReflectionFieldTypeProvider : ReflectionAttributeTypeProvider
{
    TypeSymbol ErrorTypeSymbol { get; }

    TypeSymbol? ResolveType(FieldInfo field);

    FieldInfo? ResolveRuntimeField(FieldInfo field);
}
