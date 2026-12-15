using System.Collections.Generic;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal static class PrimaryConstructorCaptureAnalysis
{
    // At declaration time member bodies are not bound yet. Remove a candidate
    // on any possible use, including a shadowed name, rather than losing storage.
    internal static void InspectMember(GreenNode member, HashSet<string> constructorOnly)
    {
        if (constructorOnly.Count == 0)
            return;

        Visit(member, constructorOnly, member.Kind, false, 0);
    }

    private static void Visit(GreenNode node, HashSet<string> constructorOnly, SyntaxKind memberKind, bool inInitializer, int depth)
    {
        // A later expansion may introduce references. Also bound recursion for
        // deeply nested expressions without allocating a red subtree.
        if (depth >= 256 || node.Kind is SyntaxKind.FreestandingMacroExpression or SyntaxKind.MacroExpansionExpression
            or SyntaxKind.MacroExpansionStatement || (inInitializer && node.Kind == SyntaxKind.SelfExpression))
        {
            constructorOnly.Clear();
            return;
        }

        // Field and property initializers bind unqualified names in the primary
        // constructor's parameter scope. Accessor bodies still require storage.
        if (node.Kind == SyntaxKind.EqualsValueClause &&
            (memberKind == SyntaxKind.FieldDeclaration || (memberKind == SyntaxKind.PropertyDeclaration && depth == 1)))
            inInitializer = true;

        if (!inInitializer && node.Kind == SyntaxKind.IdentifierName && node.GetSlot(0)?.GetValueText() is { } name)
            constructorOnly.Remove(name);

        for (var i = 0; i < node.SlotCount && constructorOnly.Count != 0; i++)
        {
            if (node.GetSlot(i) is { SlotCount: > 0 } child)
                Visit(child, constructorOnly, memberKind, inInitializer, depth + 1);
        }
    }
}
