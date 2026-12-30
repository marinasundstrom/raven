namespace Raven.CodeAnalysis.Targets;

internal sealed record RuntimeRangeSliceMembers(
    MethodSymbol GetLength,
    MethodSymbol GetOffsetAndLength,
    FieldSymbol Offset,
    FieldSymbol Length,
    MethodSymbol Slice);
