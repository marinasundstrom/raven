namespace Raven.CodeAnalysis;

internal static class StateMachineIdentity
{
    // A rebind produces new parameter symbols for the same declaration slots.
    internal static bool Matches(MethodSymbol owner, MethodSymbol method)
    {
        if (ReferenceEquals(owner, method))
            return true;

        var references = method.DeclaringSyntaxReferences;
        var originals = owner.DeclaringSyntaxReferences;
        if (references.IsDefaultOrEmpty || originals.IsDefaultOrEmpty)
            return false;

        var declaration = references[0];
        foreach (var reference in originals)
        {
            if (ReferenceEquals(reference.SyntaxTree, declaration.SyntaxTree) && reference.Span == declaration.Span)
                return owner.MethodKind == method.MethodKind && owner.IsStatic == method.IsStatic &&
                       owner.TypeParameters.Length == method.TypeParameters.Length && owner.Parameters.Length == method.Parameters.Length;
        }

        return false;
    }
}
