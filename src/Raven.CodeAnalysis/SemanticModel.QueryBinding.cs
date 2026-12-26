using System.Collections.Immutable;
using System.Diagnostics.CodeAnalysis;
using System.Linq;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

public partial class SemanticModel
{
    private bool TryResolveInvocationOperatorFromReceiver(InvocationExpressionSyntax invocation, out SymbolInfo info)
    {
        info = SymbolInfo.None;

        if (TryGetAvailableTypeInfo(invocation.Expression, out var expressionTypeInfo))
        {
            var expressionType = expressionTypeInfo.Type ?? expressionTypeInfo.ConvertedType;
            if (TryResolveInvocationOperatorFromReceiverType(expressionType, invocation, out info))
                return true;
        }

        if (TryGetAvailableSymbolInfo(invocation.Expression, out var availableExpressionInfo) &&
            TryResolveInvocationOperatorFromReceiverType(
                GetTypeFromSymbol(availableExpressionInfo.Symbol?.UnderlyingSymbol ?? availableExpressionInfo.Symbol),
                invocation,
                out info))
        {
            return true;
        }

        if (invocation.Expression is IdentifierNameSyntax receiverIdentifier &&
            TryResolveEnclosingParameterType(receiverIdentifier, out var parameterType) &&
            TryResolveInvocationOperatorFromReceiverType(parameterType, invocation, out info))
        {
            return true;
        }

        var binderInfo = GetBinder(invocation.Expression).BindSymbol(invocation.Expression);
        return TryResolveInvocationOperatorFromReceiverType(
            GetTypeFromSymbol(binderInfo.Symbol?.UnderlyingSymbol ?? binderInfo.Symbol), invocation, out info);
    }

    private bool TryResolveEnclosingParameterType(
        IdentifierNameSyntax identifier, [NotNullWhen(true)] out TypeSymbol? type)
    {
        type = null;
        var name = identifier.Identifier.ValueText;
        if (string.IsNullOrEmpty(name))
            return false;

        for (var owner = identifier.Parent; owner is not null; owner = owner.Parent)
        {
            var list = owner switch
            {
                MethodDeclarationSyntax method => method.ParameterList,
                FunctionStatementSyntax function => function.ParameterList,
                _ => null
            };
            if (list is null)
                continue;

            foreach (var parameter in list.Parameters)
            {
                if (parameter.Identifier.ValueText != name)
                    continue;

                if (parameter.TypeAnnotation?.Type is { } syntax)
                {
                    if (TryResolveAvailableTypeSyntax(syntax, out type) && type.TypeKind != TypeKind.Error)
                        return true;

                    if (syntax is NullableTypeSyntax nullable &&
                        TryResolveAvailableTypeSyntax(nullable.ElementType, out type) && type.TypeKind != TypeKind.Error)
                        return true;
                }

                // Do not recover an unresolved parameter from a shadowed declaration.
                type = (GetDeclaredSymbol(parameter) as ParameterSymbol)?.Type;
                return type is not null && type.TypeKind != TypeKind.Error;
            }
        }

        return false;
    }

    private static bool TryResolveInvocationOperatorFromReceiverType(
        TypeSymbol? receiverType,
        InvocationExpressionSyntax invocation,
        out SymbolInfo info)
    {
        info = SymbolInfo.None;

        if (receiverType is NullableTypeSymbol nullableReceiver)
            receiverType = nullableReceiver.UnderlyingType;

        if (receiverType?.GetNonNullableType() is not NamedTypeSymbol namedReceiverType ||
            namedReceiverType.TypeKind == TypeKind.Error)
        {
            return false;
        }

        var count = invocation.ArgumentList.Arguments.Count;
        MethodSymbol? first = null;
        ImmutableArray<Symbol>.Builder? candidates = null;
        foreach (var member in namedReceiverType.GetMembers("Invoke"))
        {
            if (member is not MethodSymbol { IsStatic: false } method ||
                !TryGetFastParameterCount(method, out var parameterCount) || parameterCount != count)
                continue;

            if (first is null)
            {
                first = method;
                continue;
            }

            if (candidates is null)
            {
                candidates = ImmutableArray.CreateBuilder<Symbol>();
                candidates.Add(first);
            }
            candidates.Add(method);
        }

        if (first is null)
            return false;

        info = candidates is null
            ? new SymbolInfo(first)
            : new SymbolInfo(CandidateReason.OverloadResolutionFailure, candidates.ToImmutable());
        return true;
    }

    private bool TryBindInterestRegion(
        ExpressionSyntax expression,
        [NotNullWhen(true)] out BoundExpression? boundExpression,
        bool includeExtendedExecutableRoots = false)
    {
        boundExpression = null;
        var region = GetInterestBindingRoot(expression, includeExtendedExecutableRoots);
        if (region is null || !TryGetBoundNodeForSemanticQuery(region, out var root) ||
            !TryFindBoundNodeBySyntax(root, expression, out var node) || node is not BoundExpression bound)
            return false;

        boundExpression = bound;
        if (!IsLikelyStaleInitializerExpression(expression, bound))
            return true;

        var refresh = region;
        if (TryGetEnclosingFunctionExpression(expression, out var function) &&
            TryGetContextualBindingRoot(function, out var context) && !ReferenceEquals(context, function))
            refresh = context;

        ClearCachedSemanticState(refresh);
        if (!TryGetBoundNodeForSemanticQuery(refresh, out var refreshed))
        {
            if (ReferenceEquals(refresh, region))
                return true;

            ClearCachedSemanticState(region);
            if (!TryGetBoundNodeForSemanticQuery(region, out refreshed))
                return true;
        }

        if (TryFindBoundNodeBySyntax(refreshed, expression, out var replacement) && replacement is BoundExpression updated)
            boundExpression = updated;

        return true;
    }

    private bool IsLikelyStaleInitializerExpression(ExpressionSyntax expression, BoundExpression reboundExpression)
    {
        if (reboundExpression.Type is null || !reboundExpression.Type.ContainsErrorType())
            return false;

        var declarator = expression.AncestorsAndSelf().OfType<VariableDeclaratorSyntax>().FirstOrDefault();
        if (declarator?.Initializer?.Value is null)
            return false;

        if (TryGetCachedBoundNode(declarator) is not BoundVariableDeclarator boundDeclarator ||
            boundDeclarator.Local.Type.ContainsErrorType())
        {
            return false;
        }

        return true;
    }

    private void EnsureDeclarationInterestBound(Symbol symbol)
    {
        foreach (var syntaxReference in symbol.DeclaringSyntaxReferences)
        {
            var syntax = syntaxReference.GetSyntax();
            if (syntax is null)
                continue;

            var declarationRoot = GetInterestBindingRoot(syntax, includeExtendedExecutableRoots: true);

            if (declarationRoot is null)
                continue;

            _ = GetBoundNode(declarationRoot, BoundTreeView.Original);
            return;
        }
    }

    /// <summary>
    /// Get the bound node for a specific syntax node.
    /// </summary>
    /// <param name="node">The syntax node</param>
    /// <param name="boundNode">The bound node when the lookup succeeds.</param>
    /// <returns><see langword="true"/> when a bound node is available; otherwise, <see langword="false"/>.</returns>
    private bool TryGetBoundNodeForSemanticQuery(SyntaxNode node, out BoundNode boundNode)
    {
        EnsureBindingReadyForSemanticQuery();

        EnsureContainingFreestandingMacroReplacementSyntax(node);
        if (TryGetMacroReplacementSyntax(node, out var replacementNode) &&
            !ReferenceEquals(replacementNode, node))
        {
            return TryGetBoundNodeForSemanticQuery(replacementNode, out boundNode);
        }

        if (node is GlobalStatementSyntax globalStatement)
        {
            boundNode = BindContextualRootForSemanticQuery(globalStatement);
            return true;
        }

        if (TryGetCachedBoundNode(node) is { } cachedNode &&
            !IsLikelyStaleFunctionBodyNode(cachedNode))
        {
            Compilation.PerformanceInstrumentation.SemanticQuery.RecordBoundNodeCacheHit();
            boundNode = cachedNode;
            return true;
        }

        if (TryGetContextualBindingRoot(node, out var contextualRoot) &&
            !ReferenceEquals(contextualRoot, node) &&
            contextualRoot is not CompilationUnitSyntax)
        {
            BoundNode contextualBoundRoot;
            if (TryGetCachedBoundNode(contextualRoot) is { } cachedContextualRoot &&
                !IsLikelyStaleFunctionBodyNode(cachedContextualRoot))
            {
                contextualBoundRoot = cachedContextualRoot;
            }
            else
            {
                contextualBoundRoot = BindContextualRootForSemanticQuery(contextualRoot);
            }

            if (TryFindBoundNodeBySyntax(contextualBoundRoot, node, out var contextualBoundNode))
            {
                CacheBoundNode(node, contextualBoundNode, GetBinderForIncrementalSemanticQuery(node));
                Compilation.PerformanceInstrumentation.SemanticQuery.RecordBoundNodeContextualCacheHit();
                boundNode = contextualBoundNode;
                return true;
            }
        }

        if (IsMemberInitializerExpression(node))
        {
            boundNode = BindContextualRootForSemanticQuery(node);
            return true;
        }

        Compilation.PerformanceInstrumentation.SemanticQuery.RecordBoundNodeBindFallback();
        var binder = GetBinderForIncrementalSemanticQuery(node);
        boundNode = BindNodeWithCurrentDiagnosticMode(binder, node);
        return true;
    }

    private BoundNode BindNodeWithCurrentDiagnosticMode(Binder binder, SyntaxNode node)
        => IsCollectingBindingDiagnosticsForCurrentFlow
            ? binder.GetOrBind(node)
            : binder.GetOrBindForSemanticQuery(node);
}
