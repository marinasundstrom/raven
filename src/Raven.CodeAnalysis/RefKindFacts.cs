namespace Raven.CodeAnalysis;

internal static class RefKindFacts
{
    internal static bool IsByRef(RefKind refKind)
        => refKind is RefKind.Ref or RefKind.Out or RefKind.In or RefKind.RefReadOnly or RefKind.RefReadOnlyParameter;
}
