namespace Raven.CodeAnalysis.CodeGen.Portable;

// The result is a backend-owned handle: callers never cast between CLR MethodInfo
// and native metadata builders. A builder can represent a type or assembly owner.
internal interface ICallableDefinitionBuilder<TMethod>
{
    TMethod DefineMethod(string metadataName, SourceCallablePlan plan);
}
