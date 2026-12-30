using System.Collections.Immutable;
using System.Linq;

using Raven.CodeAnalysis.Macros;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

public partial class SemanticModel
{
    private MacroSymbol? ResolveMacroReference(SyntaxNode node)
    {
        if (FindMacroInvocation(node) is { } invocation && invocation.TryGetMacroName(out var name))
            return ResolveMacroSymbol(invocation, invocation.Name, name);

        var attribute = node as DeclarationAttachmentSyntax ??
            (node.Parent is MacroClauseSyntax clause && clause.Name == node ? clause : null);
        if (attribute is not null && attribute.TryGetMacroName(out var attachedName))
        {
            var symbol = ResolveMacroSymbol(attribute, attribute.Name, attachedName);
            return symbol?.MacroKind == MacroKind.AttachedDeclaration ? symbol : null;
        }

        return null;
    }

    private static FreestandingMacroExpressionSyntax? FindMacroInvocation(SyntaxNode node)
    {
        if (node is FreestandingMacroExpressionSyntax invocation)
            return invocation;

        // Only the name and its descendants refer to the macro. Arguments
        // and bodies have their own symbols, including nested invocations.
        for (var child = node; child.Parent is { } parent; child = parent)
        {
            if (parent is FreestandingMacroExpressionSyntax enclosing && ReferenceEquals(enclosing.Name, child))
                return enclosing;
        }

        return null;
    }

    private MacroSymbol? ResolveMacroSymbol(SyntaxNode context, TypeSyntax nameSyntax, string name)
    {
        if (Compilation.TryResolveLocalMacroDeclarationSymbol(context, name, nameSyntax.GetMacroArity(), out var local, out _))
            return ConstructLocalMacroSymbol(nameSyntax, local);

        return Compilation.GetMacroRegistry().TryResolveMacroSymbol(Compilation, context, name, out var loaded, out _)
            ? loaded
            : null;
    }

    internal MacroDeclarationSymbol ConstructLocalMacroSymbol(
        TypeSyntax name,
        MacroDeclarationSymbol macroSymbol)
    {
        var typeArguments = ResolveMacroTypeArguments(name);
        if (typeArguments.IsDefaultOrEmpty)
            return macroSymbol;

        return typeArguments.Length != macroSymbol.Arity
            ? macroSymbol
            : macroSymbol.Construct(typeArguments.ToArray());
    }

    internal ImmutableArray<TypeSymbol> ResolveMacroTypeArguments(TypeSyntax name)
        => name.TryGetMacroTypeArgumentList(out var typeArgumentList)
            ? ResolveAvailableTypeArguments(typeArgumentList)
            : [];
}
