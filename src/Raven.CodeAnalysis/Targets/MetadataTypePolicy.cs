namespace Raven.CodeAnalysis.Targets;

internal static class MetadataTypePolicy
{
    internal static bool UsesSourceCore(CompilationOptions options) =>
        options.TargetPlatform == TargetPlatform.NeoCLR && options.MetadataImportOptions?.UseSourceCore == true;

    internal static SpecialType GetSelectedSpecialType(CliRuntimeContract runtime, MetadataImportOptions? imports, string name)
    {
        if (name == "System.Object" && (runtime.UsesSourceObjectRoot || imports?.ObjectAssemblyName is not null))
            return SpecialType.System_Object;

        if (imports is { PrimitiveAssemblies.Count: > 0 })
            foreach (var special in imports.PrimitiveAssemblies.Keys)
                if (runtime.GetSpecialTypeMetadataName(special) == name)
                    return special;

        return SpecialType.None;
    }
}
