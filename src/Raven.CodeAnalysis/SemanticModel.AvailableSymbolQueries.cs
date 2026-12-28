using System;
using System.Linq;
using System.Threading;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

public partial class SemanticModel
{
    public bool TryGetSymbolInfo(SyntaxNode node, out SymbolInfo info, CancellationToken cancellationToken = default)
    {
        ValidateSyntaxNode(node, nameof(node));
        using var semanticAccess = EnterSemanticAccess(cancellationToken);

        // Pattern heads are contextual: an available named-type lookup can
        // return an open definition (or an unrelated same-named type).
        if (node is TypeSyntax patternType && TryGetPatternNodeForType(patternType, out _))
        {
            info = GetSymbolInfo(node, cancellationToken);
            return HasSymbolInfo(info);
        }

        if (TryGetAvailableSymbolInfoCore(node, allowBinding: true, out info) &&
            (node is not ExpressionSyntax || !HasMethodGroupCandidates(info) &&
                ConversionExpressionBinding.MethodReferenceCast(node) is null))
            return true;

        info = GetSymbolInfo(node, cancellationToken);
        return HasSymbolInfo(info);
    }

    internal bool TryGetCachedSymbolInfo(SyntaxNode node, out SymbolInfo info)
    {
        if (TryGetSymbolMapping(node, out info) && HasSymbolInfo(info))
        {
            Compilation.PerformanceInstrumentation.SemanticQuery.RecordSymbolInfoCacheHit();
            return true;
        }

        if (TryGetCachedBoundSymbolInfo(node, out info))
            return true;

        if (node is IdentifierNameSyntax identifier)
        {
            if (identifier.Parent is InvocationExpressionSyntax invocation &&
                IsSameSyntaxNode(invocation.Expression, identifier))
            {
                if (TryGetCachedSymbolInfo(invocation, out info))
                {
                    StoreSymbolMapping(node, info);
                    return true;
                }
            }

            if (identifier.Parent is MemberAccessExpressionSyntax memberAccess)
            {
                if (IsSameSyntaxNode(memberAccess.Name, identifier))
                {
                    if (memberAccess.Parent is InvocationExpressionSyntax memberInvocation &&
                        IsSameSyntaxNode(memberInvocation.Expression, memberAccess) &&
                        TryGetCachedSymbolInfo(memberInvocation, out info))
                    {
                        StoreSymbolMapping(node, info);
                        return true;
                    }

                    if (TryGetCachedSymbolInfo(memberAccess, out info))
                    {
                        StoreSymbolMapping(node, info);
                        return true;
                    }
                }
                else if (IsSameSyntaxNode(memberAccess.Expression, identifier) &&
                         TryGetCachedBoundNode(memberAccess) is BoundMemberAccessExpression { Receiver: { } receiver })
                {
                    info = receiver.GetSymbolInfo();
                    if (HasSymbolInfo(info))
                    {
                        info = ProjectBackingFieldSymbolsToAssociatedProperty(node, info);
                        StoreSymbolMapping(node, info);
                        return true;
                    }
                }
            }

            if (identifier.Parent is MemberBindingExpressionSyntax memberBinding &&
                IsSameSyntaxNode(memberBinding.Name, identifier) &&
                TryGetCachedSymbolInfo(memberBinding, out info))
            {
                StoreSymbolMapping(node, info);
                return true;
            }
        }

        info = default;
        return false;
    }

    /// <summary>
    /// Tries to retrieve symbol information from semantic state that is already available.
    /// This method does not bind cold bodies, create operations, or run diagnostics.
    /// </summary>
    internal bool TryGetAvailableSymbolInfo(SyntaxNode node, out SymbolInfo info)
        => TryGetAvailableSymbolInfoCore(node, allowBinding: false, out info);

    private bool TryGetAvailableSymbolInfoCore(SyntaxNode node, bool allowBinding, out SymbolInfo info)
    {
        if (node is MemberBindingExpressionSyntax memberBinding &&
            TryGetMemberBindingTargetMemberSymbolInfo(memberBinding, out info))
        {
            StoreSymbolMapping(node, info);
            return true;
        }

        var identifier = node as IdentifierNameSyntax;
        var isValue = identifier is not null && IsValueIdentifierLookupContext(identifier);
        if (isValue && identifier is not null)
        {
            if (TryGetFunctionExpressionParameterReferenceSymbolInfo(identifier, allowBinding, out info))
                return true;

            if (TryGetAvailableForTargetSymbolInfo(identifier, out info))
            {
                StoreSymbolMapping(node, info);
                if (info.Symbol is { } forTargetSymbol)
                    StoreNodeInterestSymbolDescriptor(node, forTargetSymbol);
                return true;
            }

            if (TryLookupVisibleValueSymbol(identifier) is { } visibleSymbol)
                return CacheAvailableSymbol(node, visibleSymbol, out info);
        }

        if (TryGetCachedSymbolInfo(node, out info))
            return true;

        if (isValue && identifier is not null &&
            TryResolveAvailableLocalReferenceFromSyntax(identifier, out var syntaxScopedLocal))
            return CacheAvailableSymbol(node, syntaxScopedLocal, out info);

        if (identifier is not null && TryLookupAvailableAlias(identifier, out var aliasSymbol) && aliasSymbol is not null)
            return CacheAvailableSymbol(node, aliasSymbol, out info);

        if (TryGetAvailableNamespaceSymbolInfo(node, out info))
            return true;

        if (node is IdentifierNameSyntax namedTypeIdentifier &&
            IsAvailableNamedTypeLookupContext(namedTypeIdentifier) &&
            TryLookupAvailableNamedType(namedTypeIdentifier.Identifier.ValueText, 0, out var namedType) &&
            namedType is not null)
            return CacheAvailableSymbol(node, namedType, out info);

        if (TryGetAvailableMemberAccessSymbolInfo(node, out info))
            return true;

        if (TryGetCachedNodeInterestSymbolInfo(node, out info))
            return true;

        if (TryGetDeclarationSymbolInfo(node, out info))
            return true;

        info = default;
        return false;
    }

    private bool CacheAvailableSymbol(SyntaxNode node, Symbol symbol, out SymbolInfo info)
    {
        info = new SymbolInfo(symbol);
        StoreSymbolMapping(node, info);
        StoreNodeInterestSymbolDescriptor(node, symbol);
        return true;
    }

    private bool TryGetAvailableNamespaceSymbolInfo(SyntaxNode node, out SymbolInfo info)
    {
        ExpressionSyntax? namespaceExpression = node switch
        {
            MemberAccessExpressionSyntax memberAccess => memberAccess,
            SimpleNameSyntax simpleName when
                simpleName.Parent is MemberAccessExpressionSyntax parentAccess &&
                IsSameSyntaxNode(parentAccess.Name, simpleName) => parentAccess,
            SimpleNameSyntax simpleName => simpleName,
            _ => null
        };

        if (namespaceExpression is null ||
            !TryResolveAvailableNamespaceExpression(namespaceExpression, out var namespaceSymbol) ||
            namespaceSymbol is null)
        {
            info = default;
            return false;
        }

        info = new SymbolInfo(namespaceSymbol);
        StoreSymbolMapping(node, info);
        if (!ReferenceEquals(node, namespaceExpression))
            StoreSymbolMapping(namespaceExpression, info);
        StoreNodeInterestSymbolDescriptor(node, namespaceSymbol);
        return true;
    }

    private bool TryResolveAvailableNamespaceExpression(
        ExpressionSyntax expression,
        [System.Diagnostics.CodeAnalysis.NotNullWhen(true)] out NamespaceSymbol? namespaceSymbol)
    {
        namespaceSymbol = expression switch
        {
            SimpleNameSyntax simpleName =>
                Compilation.SymbolLookup.LookupNamespaceSourceFirst(null, simpleName.Identifier.ValueText),
            MemberAccessExpressionSyntax
            {
                Expression: { } receiver,
                Name: SimpleNameSyntax memberName
            } when TryResolveAvailableNamespaceExpression(receiver, out var containingNamespace) =>
                Compilation.SymbolLookup.LookupNamespaceSourceFirst(
                    containingNamespace,
                    memberName.Identifier.ValueText),
            _ => null
        };

        return namespaceSymbol is not null;
    }

    private bool TryGetAvailableForTargetSymbolInfo(IdentifierNameSyntax identifier, out SymbolInfo info)
    {
        info = SymbolInfo.None;

        if (identifier.Parent is not ForStatementSyntax forStatement ||
            !IsSameSyntaxNode(forStatement.Target, identifier) ||
            string.IsNullOrWhiteSpace(identifier.Identifier.ValueText))
        {
            return false;
        }

        var iterationType = TryGetForIterationElementType(forStatement.Expression);
        if (iterationType is null || iterationType.TypeKind == TypeKind.Error)
            return false;

        info = new SymbolInfo(CreateSyntheticInterestLocalSymbol(identifier.Identifier.ValueText, iterationType, identifier));
        return true;
    }

    private bool TryGetVisibleValueIdentifierSymbolInfo(IdentifierNameSyntax identifier, out SymbolInfo info)
    {
        info = SymbolInfo.None;

        if (!IsValueIdentifierLookupContext(identifier))
            return false;

        if (TryGetSymbolMapping(identifier, out var cachedSymbolInfo) &&
            cachedSymbolInfo.Symbol is LocalSymbol or ParameterSymbol)
        {
            info = cachedSymbolInfo;
            Compilation.PerformanceInstrumentation.SemanticQuery.RecordSymbolInfoCacheHit();
            return true;
        }

        Symbol? visibleSymbol = null;
        if (TryGetCachedBoundNode(identifier) is BoundExpression cachedValue &&
            !IsLikelyStaleFunctionBodyNode(cachedValue) &&
            cachedValue.GetSymbolInfo() is { Symbol: LocalSymbol or ParameterSymbol } cachedInfo)
        {
            visibleSymbol = cachedInfo.Symbol;
            Compilation.PerformanceInstrumentation.SemanticQuery.RecordSymbolInfoBoundCacheHit();
        }

        visibleSymbol ??= TryLookupVisibleValueSymbol(identifier);
        if (visibleSymbol is null)
            return false;

        return CacheAvailableSymbol(identifier, visibleSymbol, out info);
    }

    private static bool IsValueIdentifierLookupContext(IdentifierNameSyntax identifier)
    {
        return identifier.Parent switch
        {
            MemberAccessExpressionSyntax memberAccess when IsSameSyntaxNode(memberAccess.Name, identifier) => false,
            MemberBindingExpressionSyntax binding when IsSameSyntaxNode(binding.Name, identifier) => false,
            QualifiedNameSyntax => false,
            TypeAnnotationClauseSyntax => false,
            TypeArgumentSyntax => false,
            ImportDirectiveSyntax => false,
            AttributeSyntax => false,
            NameColonSyntax => false,
            _ => true,
        };
    }

    private bool TryGetFunctionExpressionParameterReferenceSymbolInfo(
        IdentifierNameSyntax identifier,
        bool allowBinding,
        out SymbolInfo info)
    {
        info = default;

        if (!TryGetEnclosingFunctionExpression(identifier, out var functionExpression))
            return false;

        foreach (var parameter in GetFunctionExpressionParameters(functionExpression))
        {
            if (!string.Equals(parameter.Identifier.ValueText, identifier.Identifier.ValueText, StringComparison.Ordinal))
                continue;

            if (HasShadowingLocal(identifier, functionExpression))
                return false;

            if (!TryResolveFunctionExpressionParameterSymbolFast(parameter, out var symbol) || symbol is null)
                symbol = allowBinding ? GetFunctionExpressionParameterSymbol(parameter) : null;

            return symbol is not null && CacheAvailableSymbol(identifier, symbol, out info);
        }

        return false;
    }

    private bool TryLookupAvailableAlias(IdentifierNameSyntax identifier, out AliasSymbol? alias)
    {
        alias = null;

        if (!IsAvailableNamedTypeLookupContext(identifier))
            return false;

        var name = identifier.Identifier.ValueText;
        if (string.IsNullOrEmpty(name))
            return false;

        for (var binder = GetBinderForIncrementalSemanticQuery(identifier); binder is not null; binder = binder.ParentBinder)
        {
            if (binder is not ImportBinder importBinder)
                continue;

            if (importBinder.GetAliases().TryGetValue(name, out var aliases))
            {
                alias = aliases.FirstOrDefault();
                return alias is not null;
            }
        }

        return false;
    }

    private static bool IsAvailableNamedTypeLookupContext(IdentifierNameSyntax identifier)
    {
        for (SyntaxNode? current = identifier; current is not null; current = current.Parent)
        {
            if (current is TypeSyntax)
                return true;
        }

        if (!IsLikelyTypeIdentifier(identifier.Identifier.ValueText))
            return false;

        if (identifier.Parent is InvocationExpressionSyntax invocation &&
            IsSameSyntaxNode(invocation.Expression, identifier))
        {
            return true;
        }

        return identifier.Parent is MemberAccessExpressionSyntax memberAccess &&
               IsSameSyntaxNode(memberAccess.Expression, identifier);
    }
}
