using System.Linq;

using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis;

internal readonly record struct NodeInterestSymbolDescriptor(TextSpan ReferencedSpan, SyntaxKind ReferencedKind)
{
    internal static bool TryCreate(SyntaxTree tree, Symbol symbol, out NodeInterestSymbolDescriptor descriptor)
    {
        descriptor = default;
        var references = symbol.DeclaringSyntaxReferences;
        if (references.IsDefaultOrEmpty)
            return false;

        foreach (var reference in references)
        {
            if (!ReferenceEquals(reference.SyntaxTree, tree))
                continue;

            if (reference.GetSyntax() is not SyntaxNode node)
                return false;

            // Resolving a parameter declaration yields the parameter, even when
            // the source also declares a promoted property or capture field.
            if (node is ParameterSyntax && (symbol is not ParameterSymbol || node.Ancestors().OfType<FunctionExpressionSyntax>().Any()))
                return false;

            if (node is VariableDeclaratorSyntax variable &&
                variable.Initializer?.Value.DescendantNodesAndSelf().OfType<FunctionExpressionSyntax>().Any() == true)
                return false;

            descriptor = new NodeInterestSymbolDescriptor(node.Span, node.Kind);
            return true;
        }

        return false;
    }

    internal SyntaxNode? FindDeclaration(SyntaxTree tree)
    {
        var node = tree.GetRoot().FindNode(ReferencedSpan, getInnermostNodeForTie: true);
        for (var current = node; current is not null; current = current.Parent)
        {
            if (current.Kind == ReferencedKind && current.Span == ReferencedSpan)
                return current;
        }

        return null;
    }
}
