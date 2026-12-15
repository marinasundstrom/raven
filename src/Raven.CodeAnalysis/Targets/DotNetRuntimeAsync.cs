using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.Targets;

internal static class DotNetRuntimeAsync
{
    // Lowering and emission must agree on which awaitables bypass the awaiter protocol.
    internal static string? DirectAwaitParameter(TypeSymbol? type)
    {
        if (type?.GetNonNullableType() is not NamedTypeSymbol named)
            return null;

        var definition = named.OriginalDefinition as NamedTypeSymbol ?? named;
        switch (definition.SpecialType)
        {
            case SpecialType.System_Threading_Tasks_Task:
                return "System.Threading.Tasks.Task";
            case SpecialType.System_Threading_Tasks_Task_T:
                return "System.Threading.Tasks.Task`1";
        }

        var name = definition.ToFullyQualifiedMetadataName();
        return name switch
        {
            "System.Threading.Tasks.ValueTask" => name,
            "System.Threading.Tasks.ValueTask`1" => name,
            "System.Runtime.CompilerServices.ConfiguredTaskAwaitable" => name,
            "System.Runtime.CompilerServices.ConfiguredTaskAwaitable`1" => name,
            "System.Runtime.CompilerServices.ConfiguredValueTaskAwaitable" => name,
            "System.Runtime.CompilerServices.ConfiguredValueTaskAwaitable`1" => name,
            _ => null
        };
    }
}
