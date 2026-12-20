namespace Raven.CodeAnalysis.Targets;

internal static class MetadataTypePolicy
{
    internal static bool UsesSourceCore(CompilationOptions options) =>
        options.TargetPlatform == TargetPlatform.NeoCLR && options.MetadataImportOptions?.UseSourceCore == true;

    internal static bool UsesSourcePrimitive(CompilationOptions options, SpecialType type) =>
        options.TargetPlatform == TargetPlatform.NeoCLR && options.MetadataImportOptions?.SourcePrimitiveTypes.Contains(type) == true;

    internal static bool IsImportedObjectRoot(CompilationOptions options, NamedTypeSymbol? type) =>
        options.TargetPlatform == TargetPlatform.NeoCLR &&
        type is { SpecialType: SpecialType.System_Object, ContainingAssembly: Metadata.ImportedAssemblySymbol { ResolvedArtifact: not null } };

    internal static bool IsAsyncContractType(SpecialType type) =>
        type is SpecialType.System_Threading_Tasks_Task_T or SpecialType.System_Runtime_CompilerServices_AsyncTaskMethodBuilder_T
            or SpecialType.System_Runtime_CompilerServices_IAsyncStateMachine;

    internal static bool UsesSourceAsyncProvider(CompilationOptions options, string assemblyName) =>
        options.TargetPlatform == TargetPlatform.NeoCLR && options.MetadataImportOptions?.AsyncAssemblyName == assemblyName;

    internal static SpecialType GetSelectedSpecialType(CliRuntimeContract runtime, MetadataImportOptions? imports, string name)
    {
        if (name == "System.Object" && (runtime.UsesSourceObjectRoot || imports?.ObjectAssemblyName is not null))
            return SpecialType.System_Object;

        if (imports is { PrimitiveAssemblies.Count: > 0 })
            foreach (var special in imports.PrimitiveAssemblies.Keys)
                if (runtime.GetSpecialTypeMetadataName(special) == name)
                    return special;

        // An explicitly selected async owner also controls lookup by metadata name.
        if (imports?.AsyncAssemblyName is not null)
        {
            if (runtime.GetSpecialTypeMetadataName(SpecialType.System_Threading_Tasks_Task_T) == name)
                return SpecialType.System_Threading_Tasks_Task_T;
            if (runtime.GetSpecialTypeMetadataName(SpecialType.System_Runtime_CompilerServices_AsyncTaskMethodBuilder_T) == name)
                return SpecialType.System_Runtime_CompilerServices_AsyncTaskMethodBuilder_T;
            if (runtime.GetSpecialTypeMetadataName(SpecialType.System_Runtime_CompilerServices_IAsyncStateMachine) == name)
                return SpecialType.System_Runtime_CompilerServices_IAsyncStateMachine;
        }

        return SpecialType.None;
    }
}
