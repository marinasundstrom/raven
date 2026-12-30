using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Reflection;

namespace Raven.CodeAnalysis.Metadata;

// Compilation owns target selection; the loader owns reflection resolution and caches.
internal interface ReflectionTypeServices : IntrinsicTypeServices, GenericTypeConstructionServices
{
    IEnumerable<AssemblySymbol> ReferencedAssemblySymbols { get; }

    NamespaceSymbol GlobalNamespace { get; }

    bool UsesModuleDeclarations { get; }

    bool UsesStructuralFunctions { get; }

    bool UsesSelectedObjectRoot { get; }

    RuntimeIterationContract? RuntimeIterationContract { get; }

    bool AreArrayInterfacesComplete { get; }

    bool IsSelectedDeclaration(Symbol symbol);

    SpecialType GetMetadataSpecialType(Type type);

    Type? ResolveRuntimeType(System.Reflection.TypeInfo type);

    TypeSymbol CreateStructuralFunctionType(ImmutableArray<TypeSymbol> parameters, ImmutableArray<RefKind> refKinds, TypeSymbol result);

    NamedTypeSymbol? GetTypeByMetadataName(string metadataName);

    TypeSymbol CreatePointerTypeSymbol(TypeSymbol pointedAtType);
}
