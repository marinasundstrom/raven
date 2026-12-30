using System.Diagnostics.CodeAnalysis;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

public partial class SemanticModel
{
    private BoundNode BindContextualRootForSemanticQuery(SyntaxNode contextualRoot)
    {
        if (contextualRoot is GlobalStatementSyntax globalStatement)
        {
            if (globalStatement.SyntaxTree?.GetRoot() is CompilationUnitSyntax compilationUnit)
                EnsureTopLevelCompilationUnitBound(compilationUnit);

            return TryGetCachedBoundNode(globalStatement.Statement)
                ?? BindNodeWithCurrentDiagnosticMode(GetBinderForIncrementalSemanticQuery(globalStatement.Statement), globalStatement.Statement);
        }

        if (contextualRoot is CompilationUnitSyntax contextualCompilationUnit)
        {
            EnsureTopLevelCompilationUnitBound(contextualCompilationUnit);
            return TryGetCachedBoundNode(contextualCompilationUnit)
                ?? CreateSyntheticTopLevelBlock(contextualCompilationUnit);
        }

        if (contextualRoot is ExpressionSyntax expression && IsMemberInitializerExpression(expression))
        {
            var initializer = expression.Parent!;
            var declaration = initializer.Parent!;
            var parentBinder = GetBinder(declaration);
            var initializerBinder = new BlockBinder(parentBinder.ContainingSymbol!, parentBinder);
            CacheBinder(initializer, initializerBinder);
            if (IsCollectingBindingDiagnosticsForCurrentFlow)
                return BindMemberInitializerForSemanticQuery(expression, declaration, initializerBinder);

            using var diagnosticScope = initializerBinder.Diagnostics.CreateNonReportingScope();
            return BindMemberInitializerForSemanticQuery(expression, declaration, initializerBinder);
        }

        EnsureEnclosingFunctionExpressionContextForSemanticQuery(contextualRoot);

        var contextualBinder = GetBinderForIncrementalSemanticQuery(contextualRoot);
        if (TryGetNearestBlockBinder(contextualBinder, out var blockBinder))
            blockBinder.EnsurePrecedingStatementContextForSemanticQuery(contextualRoot);

        return BindNodeWithCurrentDiagnosticMode(contextualBinder, contextualRoot);
    }

    private BoundNode BindMemberInitializerForSemanticQuery(ExpressionSyntax expression, SyntaxNode declaration,
        BlockBinder initializerBinder)
    {
        var targetType = GetDeclaredSymbol(declaration) switch
        {
            FieldSymbol field => field.Type,
            PropertySymbol property => property.Type,
            _ => null
        };
        var value = targetType is null
            ? initializerBinder.BindExpression(expression)
            : initializerBinder.BindExpressionWithTargetTypeForSemanticQuery(expression, targetType, applyAssignmentConversion: false);
        CacheBoundNode(expression, value, initializerBinder);
        return value;
    }

    private void EnsureEnclosingFunctionExpressionContextForSemanticQuery(SyntaxNode contextualRoot)
    {
        for (var current = contextualRoot.Parent; current is not null; current = current.Parent)
        {
            if (current is not FunctionExpressionSyntax functionExpression ||
                ReferenceEquals(GetFunctionExpressionRebindRoot(functionExpression), contextualRoot))
                continue;

            _ = TryGetContextualBoundFunctionExpression(functionExpression, out _);
            break;
        }
    }

    private void ClearCachedSemanticState(SyntaxNode node)
    {
        ClearCachedBinding(node, clearDelegateType: true);
        foreach (var child in node.DescendantNodes())
            ClearCachedBinding(child, clearDelegateType: true);

        // A body edit can retain the enclosing lambda's target delegate.
        for (var ancestor = node.Parent; ancestor is not null && ancestor is not CompilationUnitSyntax; ancestor = ancestor.Parent)
            ClearCachedBinding(ancestor, clearDelegateType: false);
    }

    private void ClearCachedBinding(SyntaxNode node, bool clearDelegateType)
    {
        RemoveCachedBoundNode(node);
        if (node is not CompilationUnitSyntax)
            RemoveCachedBinder(node);
        if (clearDelegateType && node is FunctionExpressionSyntax function)
            _functionExpressionDelegateTypeCache.TryRemove(function, out _);
    }

    private static bool IsLikelyStaleFunctionBodyNode(BoundNode node)
    {
        if (node is BoundErrorExpression or BoundExpression { Type.TypeKind: TypeKind.Error })
            return true;

        if (node is not BoundFunctionExpression function)
            return false;

        if (function.DelegateType?.TypeKind == TypeKind.Error || function.ReturnType?.TypeKind == TypeKind.Error)
            return true;

        foreach (var parameter in function.Parameters)
        {
            if (parameter.Type is null or { TypeKind: TypeKind.Error })
                return true;
        }

        return false;
    }

    internal bool TryGetContextualBoundFunctionExpression(
        FunctionExpressionSyntax functionExpression,
        [NotNullWhen(true)] out BoundFunctionExpression? boundFunction)
    {
        if (TryGetCachedBoundNode(functionExpression) is BoundFunctionExpression cachedFunction &&
            !IsLikelyStaleFunctionBodyNode(cachedFunction))
        {
            boundFunction = cachedFunction;
            return true;
        }

        var contextualRoot = GetFunctionExpressionRebindRoot(functionExpression);
        if (!ReferenceEquals(contextualRoot, functionExpression))
        {
            if (TryGetCachedBoundNode(contextualRoot) is { } contextualBoundRoot &&
                TryFindBoundNodeBySyntax(contextualBoundRoot, functionExpression, out var cachedContextualNode) &&
                cachedContextualNode is BoundFunctionExpression cachedContextualFunction)
            {
                if (!IsLikelyStaleFunctionBodyNode(cachedContextualFunction))
                {
                    CacheBoundNode(functionExpression, cachedContextualFunction, GetBinderForIncrementalSemanticQuery(functionExpression));
                    boundFunction = cachedContextualFunction;
                    return true;
                }

                ClearCachedSemanticState(contextualRoot);
            }

            if (TryRebindContextualFunctionExpression(functionExpression, contextualRoot, out var reboundFunction))
            {
                boundFunction = reboundFunction;
                return true;
            }
        }

        if (TryGetContextualBindingRoot(functionExpression, out var fallbackContextualRoot) &&
            !ReferenceEquals(fallbackContextualRoot, functionExpression) &&
            !ReferenceEquals(fallbackContextualRoot, contextualRoot) &&
            TryRebindContextualFunctionExpression(functionExpression, fallbackContextualRoot, out var fallbackFunction))
        {
            boundFunction = fallbackFunction;
            return true;
        }

        boundFunction = null;
        return false;
    }

    private bool TryRebindContextualFunctionExpression(
        FunctionExpressionSyntax functionExpression,
        SyntaxNode contextualRoot,
        [NotNullWhen(true)] out BoundFunctionExpression? boundFunction)
    {
        if (!_functionExpressionRebindInProgress.TryAdd(contextualRoot, 0))
        {
            boundFunction = null;
            return false;
        }

        try
        {
            var reboundRoot = BindContextualRootForSemanticQuery(contextualRoot);
            if (TryGetCachedBoundNode(functionExpression) is BoundFunctionExpression cachedAfterContextualBind &&
                !IsLikelyStaleFunctionBodyNode(cachedAfterContextualBind))
            {
                _ = TryUpgradeFunctionExpressionSymbolFromBoundFunction(functionExpression, cachedAfterContextualBind, out _);

                boundFunction = cachedAfterContextualBind;
                return true;
            }

            if (TryFindBoundNodeBySyntax(reboundRoot, functionExpression, out var reboundFunctionNode) &&
                reboundFunctionNode is BoundFunctionExpression reboundLambda)
            {
                if (IsLikelyStaleFunctionBodyNode(reboundLambda))
                {
                    ClearCachedSemanticState(contextualRoot);
                    boundFunction = null;
                    return false;
                }

                CacheBoundNode(functionExpression, reboundLambda, GetBinderForIncrementalSemanticQuery(functionExpression));
                _ = TryUpgradeFunctionExpressionSymbolFromBoundFunction(functionExpression, reboundLambda, out _);

                boundFunction = reboundLambda;
                return true;
            }

            boundFunction = null;
            return false;
        }
        finally
        {
            _functionExpressionRebindInProgress.TryRemove(contextualRoot, out _);
        }
    }
}
