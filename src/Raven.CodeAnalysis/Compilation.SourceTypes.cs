using Raven.CodeAnalysis.Targets;

namespace Raven.CodeAnalysis;

public partial class Compilation
{
    internal SpecialType GetSourceTypeSpecialType(CliRuntimeContract runtime, NamedTypeSymbol type)
    {
        if (Options.TargetPlatform != TargetPlatform.NeoCLR || type.ContainingType is not null)
            return SpecialType.None;

        var sourceSpecial = GetSourceCoreSpecialType(runtime, type);
        if (sourceSpecial != SpecialType.None)
            return sourceSpecial;

        if (runtime.UsesSourceObjectRoot && type.Name == "Object" && type.MetadataName == "Object" &&
            type.TypeKind == TypeKind.Class && type.ContainingNamespace?.ToDisplayString() == "System")
            return SpecialType.System_Object;

        if (Options.MetadataImportOptions?.AsyncAssemblyName is not { } owner || type.ContainingAssembly?.Name != owner)
            return SpecialType.None;

        return type.MetadataName switch
        {
            "AsyncStateMachine" when type.ContainingNamespace?.ToMetadataName() == "System.Runtime.CompilerServices"
                => SpecialType.System_Runtime_CompilerServices_IAsyncStateMachine,
            "Task`1" when type.ContainingNamespace?.ToMetadataName() == "System.Concurrency.Tasks"
                => SpecialType.System_Threading_Tasks_Task_T,
            "AsyncTaskMethodBuilder`1" when type.ContainingNamespace?.ToMetadataName() == "System.Runtime.CompilerServices"
                => SpecialType.System_Runtime_CompilerServices_AsyncTaskMethodBuilder_T,
            _ => SpecialType.None
        };
    }

    internal NamedTypeSymbol? GetArrayShape(TypeConstructionServices services, NamedTypeSymbol sourceType, ArrayTypeSymbol array)
    {
        if (Options.TargetPlatform != TargetPlatform.NeoCLR || Options.MetadataImportOptions?.UseSourceCore != true ||
            sourceType.SpecialType != SpecialType.System_Array || array.Rank != 1 ||
            Options.RuntimeIterationContract is not { ArrayShapeTypeName: { } name } contract)
            return null;

        var shape = services.GetTypeByMetadataName(name);
        return shape is { TypeKind: TypeKind.Class, Arity: 1 } && shape.ContainingAssembly?.Name == contract.AssemblyName
            ? shape.Construct(array.ElementType) as NamedTypeSymbol : null;
    }
}
