using System.Reflection;

namespace Raven.CodeAnalysis.Metadata;

internal interface ReflectionPropertyTypeProvider : ReflectionAttributeTypeProvider
{
    TypeSymbol ErrorTypeSymbol { get; }

    TypeSymbol? ResolveType(PropertyInfo propertyInfo);

    PropertySymbol? ResolvePropertySymbol(PropertyInfo propertyInfo);
}
