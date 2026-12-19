using System;
using System.Collections.Immutable;
using System.Reflection;

namespace Raven.CodeAnalysis.Metadata;

internal interface ReflectionNamedTypeProvider : ReflectionMethodTypeProvider,
    ReflectionFieldTypeProvider, ReflectionPropertyTypeProvider, ReflectionEventTypeProvider
{
    IntrinsicTypeServices Intrinsics { get; }

    RuntimeIterationContract? RuntimeIterationContract { get; }

    bool AreArrayInterfacesComplete { get; }

    SpecialType GetMetadataSpecialType(Type type);

    TypeParameterSymbol ResolveTypeParameter(Type type, NamedTypeSymbol declaringType);

    NamedTypeSymbol? ResolveBaseType(System.Reflection.TypeInfo type);

    ImmutableArray<NamedTypeSymbol> ResolveInterfaces(System.Reflection.TypeInfo type);
}
