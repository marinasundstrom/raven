namespace Raven.CodeAnalysis;

public partial class Compilation : EntryPointServices
{
    // Heap-async targets own startup and result adaptation instead of using a CLR bridge.
    bool EntryPointServices.UsesTargetEntryPoint =>
        Options.UseHeapAsyncStateMachines && Options.TargetCoreAssemblyName is not null;
}
