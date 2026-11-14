namespace Raven.CodeAnalysis.Targets;

internal abstract partial class CliRuntimeContract
{
    internal virtual RuntimeRangeSliceMembers? ResolveSpanSliceMembers(RuntimeContractServices compilation, TypeSymbol receiverType, TypeSymbol rangeType)
        => null;

    // Native string representation and slicing support must supply their own contract.
    internal virtual RuntimeRangeSliceMembers? ResolveStringSliceMembers(RuntimeContractServices compilation, TypeSymbol rangeType)
        => null;
}
