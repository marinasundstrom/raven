using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal static class BoundTreeRoots
{
    internal static bool IsBlockRoot(BoundNode node)
    {
        // Covers BoundBlockStatement and any future BoundBlock* node kinds.
        return node.GetType().Name.StartsWith("BoundBlock", StringComparison.Ordinal);
    }

    internal static bool IsErrorRoot(BoundNode node)
    {
        if (node is BoundErrorExpression)
            return true;

        if (node is BoundExpression expr && expr.Type is { } t && t.TypeKind == TypeKind.Error)
            return true;

        return false;
    }

    internal static void PopulateMissingSyntaxMappings(
        SemanticModel model,
        IEnumerable<BoundNode> roots,
        Dictionary<BoundNode, (SyntaxNode Syntax, Binder Binder)> nodeToSyntax)
    {
        var visited = new HashSet<BoundNode>(ReferenceEqualityComparer.Instance);
        foreach (var root in roots)
            PopulateMissingSyntaxMappings(model, root, nodeToSyntax, visited, parentBinder: null);
    }

    private static void PopulateMissingSyntaxMappings(
        SemanticModel model,
        BoundNode node,
        Dictionary<BoundNode, (SyntaxNode Syntax, Binder Binder)> nodeToSyntax,
        HashSet<BoundNode> visited,
        Binder? parentBinder)
    {
        if (!visited.Add(node))
            return;

        var binderForChildren = parentBinder;
        if (nodeToSyntax.TryGetValue(node, out var info))
            binderForChildren = info.Binder;
        else if (model.GetSyntax(node) is { } syntax)
        {
            binderForChildren = parentBinder ?? model.GetBinder(syntax);
            nodeToSyntax.Add(node, (syntax, binderForChildren));
        }

        foreach (var child in BoundTreeChildren.GetChildren(node, false, false, false))
            PopulateMissingSyntaxMappings(model, child.Node!, nodeToSyntax, visited, binderForChildren);
    }

    internal static List<(MethodSymbol Method, BoundBlockStatement Body)> GetSynthesizedMethodRoots(
        SemanticModel model,
        BoundTreeView view)
    {
        model.EnsureDeclarations();
        model.EnsureRootBinderCreated();

        HashSet<MethodSymbol>? methods = null;
        var result = new List<(MethodSymbol Method, BoundBlockStatement Body)>();

        foreach (var unionDeclaration in model.SyntaxTree.GetRoot().DescendantNodes().OfType<UnionDeclarationSyntax>())
        {
            methods ??= new HashSet<MethodSymbol>(SymbolEqualityComparer.Default);
            if (model.TryGetUnionSymbol(unionDeclaration, out var unionSymbol))
                CollectSynthesizedMethodRoots(model, view, unionSymbol, methods, result);

            foreach (var caseClause in unionDeclaration.Members.OfType<CaseDeclarationSyntax>())
            {
                if (model.TryGetUnionCaseSymbol(caseClause, out var caseSymbol))
                    CollectSynthesizedMethodRoots(model, view, caseSymbol, methods, result);
            }
        }

        return result;
    }

    private static void CollectSynthesizedMethodRoots(
        SemanticModel model,
        BoundTreeView view,
        NamedTypeSymbol containingType,
        HashSet<MethodSymbol> methods,
        List<(MethodSymbol Method, BoundBlockStatement Body)> result)
    {
        foreach (var method in containingType.GetMembers().OfType<MethodSymbol>())
        {
            if (!method.DeclaringSyntaxReferences.IsDefaultOrEmpty)
                continue;

            if (!methods.Add(method))
                continue;

            if (!model.Compilation.TryGetSynthesizedMethodBody(method, view, out var body) || body is null)
                continue;

            result.Add((method, body));
        }
    }
}
