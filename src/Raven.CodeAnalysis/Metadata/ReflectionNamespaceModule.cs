using System;
using System.Collections.Immutable;

namespace Raven.CodeAnalysis.Metadata;

internal interface ReflectionNamespaceModule : ReflectionModuleSymbol
{
    ImmutableArray<Type> GetTopLevelTypesInNamespace(string namespaceMetadataName);

    ImmutableArray<Type> GetTopLevelTypesInNamespace(string namespaceMetadataName, string name);

    bool MetadataNamespaceExists(string metadataName);

    ImmutableArray<string> GetDirectNestedNamespaceNames(string namespaceMetadataName);

    ImmutableArray<Type> GetExtensionMethodContainersInNamespace(string namespaceMetadataName, string methodName);

    NamespaceSymbol GetOrCreateNamespaceSymbol(string? namespaceName);
}
