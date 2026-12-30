using System;
using System.Linq;
using System.Threading;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

public partial class SemanticModel
{
    private bool TryGetContextualSymbolInfo(SyntaxNode node, CancellationToken cancellationToken, out SymbolInfo info)
    {
        if (ConversionExpressionBinding.MethodReferenceCast(node) is { } cast &&
            GetBoundNode(cast) is BoundDelegateCreationExpression creation)
        {
            info = creation.GetSymbolInfo();
            StoreSymbolMapping(node, info);
            return true;
        }

        if (node is ConstructorInitializerSyntax { Parent: ConstructorDeclarationSyntax declaration })
        {
            Compilation.EnsureSourceDeclarationsComplete();
            EnsureDeclarations();
            EnsureConstructorInitializersBound();
            info = GetDeclaredSymbol(declaration) is SourceMethodSymbol { ConstructorInitializer: { } initializer }
                ? new SymbolInfo(initializer.Constructor)
                : SymbolInfo.None;
            return true;
        }

        if (ResolveMacroReference(node) is { } macro)
            return CacheAvailableSymbol(node, macro, out info);

        EnsureContainingFreestandingMacroReplacementSyntax(node);
        if (TryGetMacroReplacementSyntax(node, out var replacement) && !ReferenceEquals(replacement, node))
        {
            info = GetSymbolInfo(replacement, cancellationToken);
            StoreSymbolMapping(node, info);
            return true;
        }

        if (node is IdentifierNameSyntax identifier && GetMacroParameterReference(identifier) is { } parameter)
            return CacheAvailableSymbol(node, parameter, out info);

        if (TryGetPipeInvocationSymbolInfo(node, out info))
            return CacheProjectedSymbolInfo(node, info, out info);

        if (node is AttributeSyntax attribute && BindAttribute(attribute)?.AttributeConstructor is { } constructor)
            return CacheAvailableSymbol(node, constructor, out info);

        if (node is SimpleNameSyntax name && name is IdentifierNameSyntax or GenericNameSyntax &&
            TryGetCasePatternHeadSymbol(name, out var caseSymbol))
            return CacheAvailableSymbol(node, caseSymbol, out info);

        if (node is IdentifierNameSyntax property && TryGetPropertySubpatternMemberSymbol(property, out var member))
            return CacheAvailableSymbol(node, member, out info);

        if (node is TypeSyntax typeSyntax)
        {
            if (TryGetProjectedPatternTypeSymbol(typeSyntax, out var projected))
                return CacheAvailableSymbol(node, projected, out info);

            if (IsExplicitTypeSyntaxContext(typeSyntax))
            {
                if (typeSyntax is IdentifierNameSyntax typeName &&
                    TryLookupAvailableAlias(typeName, out var alias) && alias is not null)
                    return CacheAvailableSymbol(node, alias, out info);

                if (GetTypeInfo(typeSyntax).Type is { TypeKind: not TypeKind.Error } type)
                    return CacheAvailableSymbol(node, type, out info);
            }
        }

        if (node is IdentifierNameSyntax reference && IsValueIdentifierLookupContext(reference) &&
            TryGetFunctionExpressionParameterReferenceSymbolInfo(reference, allowBinding: true, out info))
            return true;

        if (TryGetInvocationTargetSymbolInfo(node, out info, cancellationToken))
            return CacheProjectedSymbolInfo(node, info, out info);

        if (node is MemberBindingExpressionSyntax binding && TryGetMemberBindingTargetMemberSymbolInfo(binding, out info))
        {
            StoreSymbolMapping(node, info);
            return true;
        }

        if (node is IdentifierNameSyntax value)
            return TryGetContextualIdentifierInfo(value, cancellationToken, out info);

        info = default;
        return false;
    }

    private bool CacheProjectedSymbolInfo(SyntaxNode node, SymbolInfo candidate, out SymbolInfo info)
    {
        info = ProjectBackingFieldSymbolsToAssociatedProperty(node, candidate);
        StoreSymbolMapping(node, info);
        return true;
    }

    private bool TryGetContextualIdentifierInfo(IdentifierNameSyntax identifier, CancellationToken cancellationToken, out SymbolInfo info)
    {
        var name = identifier.Identifier.ValueText;
        if (identifier.Parent is MemberAccessExpressionSyntax access && IsSameSyntaxNode(access.Name, identifier) &&
            access.Parent is InvocationExpressionSyntax invocation && IsSameSyntaxNode(invocation.Expression, access))
        {
            if (ShouldUseDirectTypeMemberFastPath(access.Expression) &&
                TryResolveAvailableTypeExpression(access.Expression, out var receiver) &&
                TryCreateAvailableInvocationSymbolInfo(receiver.GetMembers(name).OfType<MethodSymbol>(), invocation, out info))
            {
                CacheProjectedSymbolInfo(identifier, info, out info);
                StoreSymbolMapping(access, info);
                StoreSymbolMapping(invocation, info);
                return true;
            }

            if (TryGetAvailableInvocationSymbolInfo(invocation, out info))
            {
                info = ProjectBackingFieldSymbolsToAssociatedProperty(identifier, info);
                if (HasSymbolInfo(info))
                {
                    StoreSymbolMapping(identifier, info);
                    return true;
                }
            }

            info = GetSymbolInfo(invocation, cancellationToken);
            if (HasSymbolInfo(info))
            {
                if (info.Symbol is null && TryChoosePreferredCandidate(info.CandidateSymbols, name, out var preferred))
                    info = new SymbolInfo(preferred);

                return CacheProjectedSymbolInfo(identifier, info, out info);
            }
        }

        if (identifier.Parent is InvocationExpressionSyntax pipeline && IsSameSyntaxNode(pipeline.Expression, identifier) &&
            TryLookupPipelineInvocationSymbol(pipeline, name, out info))
            return CacheProjectedSymbolInfo(identifier, info, out info);

        if (identifier.Parent is WithAssignmentSyntax assignment && IsSameSyntaxNode(assignment.Name, identifier) &&
            TryGetWithAssignmentMemberSymbolInfo(assignment, out info) ||
            identifier.Parent is NameColonSyntax { Parent: ArgumentSyntax argument } colon &&
            IsSameSyntaxNode(colon.Name, identifier) && TryGetArgumentParameterSymbolInfo(argument, out info))
        {
            StoreSymbolMapping(identifier, info);
            return true;
        }

        // Visible locals and parameters take priority over contextual method groups.
        if (TryGetVisibleValueIdentifierSymbolInfo(identifier, out info))
            return true;

        if (TryGetContextualArgumentSymbolInfo(identifier, out info))
        {
            StoreSymbolMapping(identifier, info);
            return true;
        }

        info = default;
        return false;
    }

    private ParameterSymbol? GetMacroParameterReference(IdentifierNameSyntax identifier)
    {
        if (!IsValueIdentifierLookupContext(identifier) ||
            identifier.FirstAncestorOrSelf<MacroDeclarationSyntax>() is not { } declaration)
            return null;

        Compilation.EnsureSourceDeclarationsDeclared();
        if (!TryGetMacroSymbol(declaration, out var macro))
            return null;

        var name = identifier.Identifier.ValueText;
        foreach (var parameter in macro.Parameters)
        {
            if (string.Equals(parameter.Name, name, StringComparison.Ordinal))
                return parameter;
        }

        return null;
    }

    private static bool HasMethodGroupCandidates(SymbolInfo info)
    {
        if (info.Symbol is not null || info.CandidateSymbols.IsDefaultOrEmpty)
            return false;

        foreach (var candidate in info.CandidateSymbols)
        {
            if (candidate is MethodSymbol)
                return true;
        }

        return false;
    }

    private bool TryCompleteAvailableSymbolInfo(SyntaxNode node, SymbolInfo available, out SymbolInfo info)
    {
        info = available;
        if (node is ExpressionSyntax expression && GetMethodGroupTarget(expression, available) is { } target)
        {
            if (!TryBindMethodGroupToTarget(expression, target, out info))
                return false;
        }
        else if (available.Symbol is { } symbol)
        {
            StoreNodeInterestSymbolDescriptor(node, symbol);
        }

        StoreSymbolMapping(node, info);
        return true;
    }

    private TypeSymbol? GetMethodGroupTarget(ExpressionSyntax expression, SymbolInfo info)
        => HasMethodGroupCandidates(info) &&
           TryGetTargetTypeForExpression(expression, out var type) &&
           type is { TypeKind: TypeKind.Delegate } ? type : null;

    private bool TryBindTargetTypedMethodGroup(ExpressionSyntax expression, SymbolInfo currentInfo, out SymbolInfo info)
    {
        info = default;
        return GetMethodGroupTarget(expression, currentInfo) is { } target &&
            TryBindMethodGroupToTarget(expression, target, out info);
    }

    private bool TryBindMethodGroupToTarget(ExpressionSyntax expression, TypeSymbol targetType, out SymbolInfo info)
    {
        info = default;
        var binder = GetBinderForIncrementalSemanticQuery(expression);
        if (!TryGetNearestBlockBinder(binder, out var blockBinder))
            return false;

        var resolved = blockBinder.BindExpressionWithTargetTypeForSemanticQuery(expression, targetType).GetSymbolInfo();
        if (resolved.Symbol is null)
            return false;

        info = resolved;
        return true;
    }
}
