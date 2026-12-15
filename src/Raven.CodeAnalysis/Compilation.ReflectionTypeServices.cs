using System;
using System.Collections.Immutable;
using System.Reflection;

using Raven.CodeAnalysis.Metadata;
using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis;

public partial class Compilation : ReflectionTypeServices
{
    bool ReflectionTypeServices.UsesModuleDeclarations => Options.TargetPlatform == TargetPlatform.NeoCLR;

    bool ReflectionTypeServices.UsesStructuralFunctions => UsesStructuralFunctions;

    bool ReflectionTypeServices.UsesSelectedObjectRoot => UsesSourceObjectRoot ||
        Options.TargetPlatform == TargetPlatform.NeoCLR && Options.MetadataImportOptions?.ObjectAssemblyName is not null;

    RuntimeIterationContract? ReflectionTypeServices.RuntimeIterationContract => Options.RuntimeIterationContract;

    bool ReflectionTypeServices.AreArrayInterfacesComplete => Options.RuntimeIterationContract is null || SourceDeclarationsComplete;

    bool ReflectionTypeServices.IsSelectedDeclaration(Symbol symbol) => symbol is not TypeSymbol type ||
        Options.MetadataImportOptions?.PrimitiveAssemblies.TryGetValue(type.SpecialType, out var provider) != true ||
        type.ContainingAssembly?.Name == provider;

    SpecialType ReflectionTypeServices.GetMetadataSpecialType(Type type)
    {
        var assemblyName = type.Assembly.GetName().Name;
        var metadataName = Targets.NeoClrCliCompatibility.GetSpecialTypeMetadataName(
            Options, assemblyName, type.IsValueType, type.FullName);
        var asyncAssemblyName = Options.MetadataImportOptions?.AsyncAssemblyName
            ?? Options.MetadataImportOptions?.CoreAssemblyName ?? Options.TargetCoreAssemblyName;
        var specialType = PESpecialTypeFacts.Classify(metadataName,
            metadataName == RuntimeAsyncStateMachineTypeName && assemblyName == asyncAssemblyName);
        return specialType != SpecialType.None ? specialType : type.IsArray ? SpecialType.System_Array : SpecialType.None;
    }

    Type? ReflectionTypeServices.ResolveRuntimeType(System.Reflection.TypeInfo type) => DotNetHostRuntime.ResolveRuntimeType(type);

    TypeSymbol ReflectionTypeServices.CreateStructuralFunctionType(ImmutableArray<TypeSymbol> parameters, ImmutableArray<RefKind> refKinds, TypeSymbol result)
        => new StructuralFunctionTypeSymbol(parameters, refKinds, result, GetSpecialType(SpecialType.System_Object), this);

    bool GenericTypeConstructionServices.IsRuntimeArrayShape(NamedTypeSymbol definition) => IsRuntimeArrayShape(definition);
}
