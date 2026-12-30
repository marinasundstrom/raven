using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.CodeGen;

// Materialize synthesized types before registering builders. Extension symbols
// must be queried after all trees have been prepared, in declaration order.
internal static class BodyLoweringPreparation
{
    internal static List<(SemanticModel Model, ExtensionDeclarationSyntax Declaration)>? Prepare(Compilation compilation)
    {
        List<(SemanticModel, ExtensionDeclarationSyntax)>? extensions = null;
        List<FunctionStatementSyntax>? functions = null;
        List<AccessorDeclarationSyntax>? accessors = null;
        List<FunctionExpressionSyntax>? lambdas = null;

        foreach (var tree in compilation.SyntaxTrees)
        {
            var model = compilation.GetSemanticModel(tree);
            var root = tree.GetRoot();
            if (HasGlobals(root))
                PrepareTopLevel(compilation, model, root);

            // Walk once, keeping the original per-tree pass order. Reuse the
            // pending lists across files and allocate only for kinds we see.
            foreach (var node in root.DescendantNodes())
            {
                switch (node)
                {
                    case MethodDeclarationSyntax method:
                        model.GetDeclaredSymbol(method);
                        PrepareBody(model, method.Body, method.ExpressionBody);
                        break;
                    case FunctionStatementSyntax function:
                        (functions ??= []).Add(function);
                        break;
                    case AccessorDeclarationSyntax accessor:
                        (accessors ??= []).Add(accessor);
                        break;
                    case FunctionExpressionSyntax lambda:
                        (lambdas ??= []).Add(lambda);
                        break;
                    case ExtensionDeclarationSyntax extension:
                        (extensions ??= []).Add((model, extension));
                        break;
                }
            }

            if (functions is not null)
            {
                foreach (var function in functions)
                {
                    model.GetDeclaredSymbol(function);
                    PrepareBody(model, function.Body, function.ExpressionBody);
                }
                functions.Clear();
            }
            if (accessors is not null)
            {
                foreach (var accessor in accessors)
                    PrepareBody(model, accessor.Body, accessor.ExpressionBody, includeOriginal: false);
                accessors.Clear();
            }
            if (lambdas is not null)
            {
                foreach (var lambda in lambdas)
                    model.GetBoundNode(lambda, BoundTreeView.Lowered);
                lambdas.Clear();
            }
        }
        return extensions;
    }

    private static void PrepareBody(SemanticModel model, BlockStatementSyntax? body,
        ArrowExpressionClauseSyntax? arrow, bool includeOriginal = true)
    {
        if (body is not null)
        {
            if (includeOriginal)
                model.GetBoundNode(body, BoundTreeView.Original);
            model.GetBoundNode(body, BoundTreeView.Lowered);
        }
        if (arrow is not null)
            model.GetBoundNode(arrow.Expression, BoundTreeView.Lowered);
    }

    private static bool HasGlobals(CompilationUnitSyntax root)
    {
        foreach (var member in root.Members)
        {
            if (member is GlobalStatementSyntax)
                return true;
            if (member is FileScopedNamespaceDeclarationSyntax file)
                foreach (var nested in file.Members)
                    if (nested is GlobalStatementSyntax)
                        return true;
        }
        return false;
    }

    private static void PrepareTopLevel(Compilation compilation, SemanticModel model, CompilationUnitSyntax root)
    {
        model.GetBoundNode(root, BoundTreeView.Lowered);
        var globals = compilation.GetBindableGlobalStatements(root);
        var program = compilation.GetOrCreateTopLevelProgram(root, compilation.SourceGlobalNamespace, globals);
        if (program.Async is { } main && model.GetBoundNode(root, BoundTreeView.Original) is BoundBlockStatement body &&
            AsyncLowerer.ShouldRewrite(main, body))
            AsyncLowerer.Rewrite(main, body);
    }
}
