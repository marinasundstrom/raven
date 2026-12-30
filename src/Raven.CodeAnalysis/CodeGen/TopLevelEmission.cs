using System.Collections.Generic;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.CodeGen;

internal static class TopLevelEmission
{
    internal static void Emit(MethodBodyGenerator host, Scope scope, SemanticModel model, CompilationUnitSyntax root)
    {
        if (host.MethodSymbol is SourceMethodSymbol source)
        {
            if (model.GetBoundNode(root, BoundTreeView.Lowered) is BoundBlockStatement lowered)
            {
                host.EmitLoweredBody(lowered);
                return;
            }

            if (source.IsAsync)
            {
                var original = model.GetBoundNode(root, BoundTreeView.Original) as BoundBlockStatement
                    ?? BuildAsyncBlock(model, root);
                host.EmitLoweredBody(AsyncLowerer.ShouldRewrite(source, original)
                    ? AsyncLowerer.Rewrite(source, original)
                    : original);
                return;
            }
        }

        // Preserve slot order (ordinary locals, then resources) and define functions
        // only after their captures have slots. Walk the syntax tree just once.
        List<UseDeclarationStatementSyntax>? resources = null;
        List<FunctionStatementSyntax>? functions = null;
        foreach (var node in root.DescendantNodes())
        {
            switch (node)
            {
                case LocalDeclarationStatementSyntax local:
                    Declare(host, scope, model, local.Declaration, null);
                    break;
                case UseDeclarationStatementSyntax resource:
                    (resources ??= []).Add(resource);
                    break;
                case FunctionStatementSyntax function:
                    (functions ??= []).Add(function);
                    break;
            }
        }

        var disposables = ImmutableArray.CreateBuilder<LocalSymbol>();
        if (resources is not null)
        {
            foreach (var resource in resources)
                Declare(host, scope, model, resource.Declaration, resource.Parent is GlobalStatementSyntax ? disposables : null);
        }

        if (functions is not null)
        {
            foreach (var function in functions)
                FunctionBodyEmission.DefineLocalFunction(host, model, function);
        }

        MethodBlockEmission.EmitTopLevel(host, scope, model, Statements(root), disposables.ToImmutable());
    }

    private static void Declare(MethodBodyGenerator host, Scope scope, SemanticModel model,
        VariableDeclarationSyntax declaration, ImmutableArray<LocalSymbol>.Builder? disposables)
    {
        foreach (var declarator in declaration.Declarators)
        {
            if (model.GetDeclaredSymbol(declarator) is not LocalSymbol { Type: { } type } local)
                continue;

            var builder = host.ILGenerator.DeclareLocal(host.ResolveClrType(type));
            builder.SetLocalSymInfo(local.Name);
            scope.AddLocal(local, builder);
            disposables?.Add(local);
        }
    }

    private static BoundBlockStatement BuildAsyncBlock(SemanticModel model, CompilationUnitSyntax root)
    {
        var statements = ImmutableArray.CreateBuilder<BoundStatement>();
        var disposables = ImmutableArray.CreateBuilder<LocalSymbol>();
        foreach (var syntax in Statements(root))
        {
            if (model.GetBoundNode(syntax, BoundTreeView.Original) is BoundStatement statement)
                statements.Add(statement);

            if (syntax is not UseDeclarationStatementSyntax resource)
                continue;

            foreach (var declarator in resource.Declaration.Declarators)
            {
                if (model.GetDeclaredSymbol(declarator) is LocalSymbol local)
                    disposables.Add(local);
            }
        }

        return new BoundBlockStatement(statements.ToImmutable(), disposables.ToImmutable());
    }

    internal static IEnumerable<StatementSyntax> Statements(CompilationUnitSyntax root)
    {
        foreach (var member in root.Members)
        {
            if (member is GlobalStatementSyntax global && global.Statement is not FunctionStatementSyntax)
                yield return global.Statement;
            else if (member is FileScopedNamespaceDeclarationSyntax file)
            {
                foreach (var nested in file.Members)
                {
                    if (nested is GlobalStatementSyntax item && item.Statement is not FunctionStatementSyntax)
                        yield return item.Statement;
                }
            }
        }
    }
}
