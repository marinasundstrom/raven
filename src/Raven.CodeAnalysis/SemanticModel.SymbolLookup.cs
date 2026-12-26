using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

public partial class SemanticModel
{
    private bool TryGetSymbolBeforeBinding(SyntaxNode node, out SymbolInfo info)
    {
        if (TryGetSymbolFromSemanticState(node, out info) ||
            TryGetSymbolBeforeDeclarations(node, out info))
            return true;

        EnsureDeclarations();
        EnsureMemberSignaturesDeclared();
        if (SyntaxTree.GetRoot() is CompilationUnitSyntax compilationUnit)
            EnsureTopLevelFunctionDeclarations(compilationUnit);

        return TryGetAvailableSymbolInfo(node, out var available) &&
            HasSymbolInfo(available) &&
            TryCompleteAvailableSymbolInfo(node, available, out info);
    }

    private bool TryGetSymbolFromSemanticState(SyntaxNode node, out SymbolInfo info)
    {
        // TryGetCachedSymbolInfo already accounts for mapping and bound-node hits.
        if (TryGetCachedSymbolInfo(node, out var cached))
        {
            if (node is ExpressionSyntax expression &&
                TryBindTargetTypedMethodGroup(expression, cached, out info))
            {
                StoreSymbolMapping(node, info);
                return true;
            }

            return CacheProjectedSymbolAndDescriptor(node, cached, out info);
        }

        if (TryGetCachedNodeInterestSymbolInfo(node, out var interest))
        {
            Compilation.PerformanceInstrumentation.SemanticQuery.RecordSymbolInfoCacheHit();
            return CacheProjectedSymbolInfo(node, interest, out info);
        }

        if (TryGetPatternConstantValueSymbolInfo(node, out info))
        {
            StoreSymbolMapping(node, info);
            return true;
        }

        if (node is ExpressionSyntax source &&
            TryGetCachedBoundNode(source) is BoundExpression bound &&
            !IsLikelyStaleFunctionBodyNode(bound))
        {
            var candidate = bound.GetSymbolInfo();
            if (HasSymbolInfo(candidate))
            {
                if (!TryBindTargetTypedMethodGroup(source, candidate, out info))
                    return CacheProjectedSymbolInfo(node, candidate, out info);

                StoreSymbolMapping(node, info);
                return true;
            }
        }

        info = default;
        return false;
    }

    private bool TryGetSymbolBeforeDeclarations(SyntaxNode node, out SymbolInfo info)
    {
        if (TryGetAvailableInvocationSymbolInfo(node, out var invocation))
        {
            info = ProjectBackingFieldSymbolsToAssociatedProperty(node, invocation);
            if (HasSymbolInfo(info))
            {
                StoreSymbolMapping(node, info);
                return true;
            }
        }

        if (node is IdentifierNameSyntax identifier && identifier.Parent is MemberAccessExpressionSyntax access &&
            IsSameSyntaxNode(access.Expression, identifier) &&
            TryGetReceiverCollisionSymbol(identifier, access, out info))
            return true;

        // A method group awaiting its delegate context must retry after declarations.
        if (TryGetAvailableSymbolInfo(node, out var available) && HasSymbolInfo(available))
            return TryCompleteAvailableSymbolInfo(node, available, out info);

        if (node is IdentifierNameSyntax member && member.Parent is MemberAccessExpressionSyntax parent &&
            IsSameSyntaxNode(parent.Name, member) &&
            TryResolveMemberAccessFromVisibleReceiver(parent, member, out var resolved))
            return CacheProjectedSymbolAndDescriptor(node, resolved, out info);

        if (TryGetNodeInterestSymbolInfo(node, out var interest))
            return CacheProjectedSymbolInfo(node, interest, out info);

        info = default;
        return false;
    }

    private bool TryGetReceiverCollisionSymbol(IdentifierNameSyntax receiver, MemberAccessExpressionSyntax access, out SymbolInfo info)
    {
        // Only the member context can distinguish static access from an instance
        // member on a differently typed value with the same name as the type.
        var name = receiver.Identifier.ValueText;
        if (TryLookupAvailableNamedType(name, 0, out _) &&
            GetBinderForIncrementalSemanticQuery(receiver).LookupSymbol(name) is LocalSymbol or ParameterSymbol or FieldSymbol or PropertySymbol &&
            TryGetBoundNodeForSemanticQuery(access, out _) &&
            TryGetCachedBoundNode(receiver) is BoundExpression bound)
        {
            var candidate = bound.GetSymbolInfo();
            if (HasSymbolInfo(candidate))
                return CacheProjectedSymbolInfo(receiver, candidate, out info);
        }

        info = default;
        return false;
    }

    private bool CacheProjectedSymbolAndDescriptor(SyntaxNode node, SymbolInfo candidate, out SymbolInfo info)
    {
        info = ProjectBackingFieldSymbolsToAssociatedProperty(node, candidate);
        if (info.Symbol is { } symbol)
            StoreNodeInterestSymbolDescriptor(node, symbol);

        StoreSymbolMapping(node, info);
        return true;
    }
}
