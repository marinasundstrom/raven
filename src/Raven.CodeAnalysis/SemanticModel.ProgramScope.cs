using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;
using System.Threading;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

public partial class SemanticModel
{
    private void BindPrecedingGlobalStatementsForScope(
        SyntaxNode root,
        GlobalStatementSyntax owner,
        Binder ownerBinder,
        bool requireCompleteDeclarations)
    {
        BindGlobalStatementsForScope((owner.Parent ?? root).ChildNodes().OfType<GlobalStatementSyntax>(),
            ownerBinder, requireCompleteDeclarations, owner);
    }

    private void BindGlobalStatementDeclarationsForScope(
        SyntaxNode root,
        Binder ownerBinder,
        bool requireCompleteDeclarations)
    {
        var globals = root is CompilationUnitSyntax compilationUnit
            ? Compilation.GetBindableGlobalStatements(compilationUnit)
            : root.DescendantNodesAndSelf().OfType<GlobalStatementSyntax>();
        BindGlobalStatementsForScope(globals, ownerBinder, requireCompleteDeclarations);
    }

    private void BindGlobalStatementsForScope(IEnumerable<GlobalStatementSyntax> globals,
        Binder ownerBinder, bool requireCompleteDeclarations, GlobalStatementSyntax? before = null)
    {
        var scopeBinder = !requireCompleteDeclarations && TryGetNearestBlockBinder(ownerBinder, out var block)
            ? block : null;
        foreach (var global in globals)
        {
            if (before is not null && global.Span.Start >= before.Span.Start)
                break;

            if (requireCompleteDeclarations)
                GetBinder(global.Statement).GetOrBind(global.Statement);
            else
                (scopeBinder ?? GetBinderForIncrementalSemanticQuery(global.Statement)).EnsureStatementDeclarations(global.Statement);
        }
    }

    internal void EnsurePrecedingGlobalStatementsBoundForSemanticQuery(SyntaxNode contextNode)
    {
        using var semanticAccess = EnterSemanticAccess(CancellationToken.None);
        using var semanticQueryBinding = EnterSemanticQueryBinding();

        if (contextNode.FirstAncestorOrSelf<GlobalStatementSyntax>() is not { } globalOwner ||
            contextNode.SyntaxTree?.GetRoot() is not CompilationUnitSyntax root)
        {
            return;
        }

        BindPrecedingGlobalStatementsForScope(root, globalOwner, GetBinder(globalOwner), requireCompleteDeclarations: true);
    }

    private void PrimeContextualFunctionExpressions(SyntaxNode root)
    {
        foreach (var node in root.DescendantNodes())
        {
            if (node is ParameterSyntax parameter && parameter.FirstAncestorOrSelf<FunctionExpressionSyntax>() is not null)
                _ = GetFunctionExpressionParameterSymbol(parameter);
        }
    }

    private static TopLevelBinder? FindTopLevelBinder(Binder? binder)
    {
        for (var current = binder; current is not null; current = current.ParentBinder)
        {
            if (current is TopLevelBinder topLevel)
                return topLevel;
        }

        return null;
    }

    private static SourceMethodSymbol? TryGetTopLevelMainMethod(Binder binder)
        => FindTopLevelBinder(binder)?.ScriptMethod;

    private Binder GetProgramBinder(SyntaxNode node, bool ensureSourceDeclarations)
        => ensureSourceDeclarations ? GetBinder(node) : GetBinderForIncrementalSemanticQuery(node);

    // Block namespace members participate in declaration indexing, but never in the program's local scope.
    private static ImmutableArray<GlobalStatementSyntax> GetProgramFunctions(FileScopeInfo scope)
        => scope.Functions.RemoveAll(static global => global.Parent is NamespaceDeclarationSyntax);

    private void EnsureTopLevelCompilationUnitBound(
        CompilationUnitSyntax compilationUnit,
        bool ensureSourceDeclarations = true,
        bool inferReturnTypeOnly = false)
    {
        if (TryGetCachedBoundNode(compilationUnit) is not null)
            return;

        var scope = Compilation.GetFileScopeInfo(compilationUnit);
        var globals = GetTopLevelGlobalStatements(compilationUnit, scope);
        if (globals.Count == 0)
            return;

        var topLevelBinder = FindTopLevelBinder(GetProgramBinder(compilationUnit, ensureSourceDeclarations))
            ?? FindTopLevelBinder(GetProgramBinder(globals[0], ensureSourceDeclarations));
        if (topLevelBinder is null)
            return;

        EnsureProgramFunctions(compilationUnit, topLevelBinder, GetProgramFunctions(scope), ensureSourceDeclarations);
        if (inferReturnTypeOnly)
            topLevelBinder.ApplyInferredTopLevelReturnTypes(globals);
        else
            topLevelBinder.BindGlobalStatements(globals);
    }

    internal void EnsureTopLevelFunctionDeclarations(
        CompilationUnitSyntax compilationUnit,
        bool ensureSourceDeclarations = true)
    {
        var scope = Compilation.GetFileScopeInfo(compilationUnit);
        var functions = GetProgramFunctions(scope);
        if (functions.IsEmpty)
            return;

        var topLevelBinder = FindTopLevelBinder(GetProgramBinder(compilationUnit, ensureSourceDeclarations));
        if (topLevelBinder is null && scope.Globals.Count > 0)
            topLevelBinder = FindTopLevelBinder(GetProgramBinder(scope.Globals[0], ensureSourceDeclarations));

        EnsureProgramFunctions(compilationUnit, topLevelBinder, functions, ensureSourceDeclarations);
    }

    private void EnsureProgramFunctions(CompilationUnitSyntax compilationUnit, TopLevelBinder? topLevelBinder,
        ImmutableArray<GlobalStatementSyntax> functionGlobals, bool ensureSourceDeclarations)
    {
        if (functionGlobals.IsEmpty)
            return;

        topLevelBinder?.DeclareGlobalFunctions(functionGlobals);

        foreach (var global in functionGlobals)
        {
            if (global.Statement is FunctionStatementSyntax function)
            {
                var declared = GetDeclaredSymbol(function) as MethodSymbol;
                if (declared is null ||
                    declared is SourceMethodSymbol { IsSignatureSkeleton: true } ||
                    !declared.DeclaringSyntaxReferences.Any(reference =>
                        reference.SyntaxTree == function.SyntaxTree &&
                        reference.Span == function.Span))
                {
                    var parentBinder = (Binder?)topLevelBinder ?? GetProgramBinder(compilationUnit, ensureSourceDeclarations);
                    var functionBinder = new FunctionBinder(parentBinder, function);
                    _ = functionBinder.GetMethodSymbol();
                }
            }
        }
    }

    private IReadOnlyList<GlobalStatementSyntax> GetTopLevelGlobalStatements(CompilationUnitSyntax compilationUnit, FileScopeInfo scope)
    {
        if (scope.Functions.IsEmpty || Compilation.IsSubmission || !Compilation.HasRunnableFileScopeCode(compilationUnit))
            return scope.Globals;

        var statements = new List<GlobalStatementSyntax>(scope.Globals.Count + scope.Functions.Length);
        foreach (var member in compilationUnit.Members)
        {
            if (member is GlobalStatementSyntax global)
                statements.Add(global);
            else if (member is FileScopedNamespaceDeclarationSyntax fileScoped)
            {
                foreach (var nested in fileScoped.Members)
                {
                    if (nested is GlobalStatementSyntax statement)
                        statements.Add(statement);
                }
            }
        }

        return statements;
    }

    private BoundBlockStatement CreateSyntheticTopLevelBlock(CompilationUnitSyntax compilationUnit)
    {
        var statements = new List<BoundStatement>();
        var localsToDispose = ImmutableArray.CreateBuilder<LocalSymbol>();

        foreach (var global in GetTopLevelGlobalStatements(compilationUnit, Compilation.GetFileScopeInfo(compilationUnit)))
        {
            if (TryGetCachedBoundNode(global.Statement) is BoundStatement cachedStatement)
            {
                statements.Add(cachedStatement);
            }
            else if (BindNodeWithCurrentDiagnosticMode(GetBinder(global.Statement), global.Statement) is BoundStatement boundStatement)
            {
                statements.Add(boundStatement);
            }

            if (global.Statement is UseDeclarationStatementSyntax { InBlockClause: null } useDeclaration)
            {
                foreach (var declarator in useDeclaration.Declaration.Declarators)
                {
                    if (GetDeclaredSymbol(declarator) is LocalSymbol localSymbol)
                        localsToDispose.Add(localSymbol);
                }
            }
        }

        return new BoundBlockStatement(statements, localsToDispose.ToImmutable());
    }
}
