using System.Diagnostics.CodeAnalysis;
using System.Threading;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

public partial class SemanticModel
{
    private readonly AsyncLocal<AvailableLocalBindingQuery?> _availableLocalBindingQuery = new();

    private sealed class AvailableLocalBindingQuery
    {
        public HashSet<AvailableLocalBindingKey> Active { get; } = new();
        public HashSet<AvailableLocalBindingKey>? Failed { get; set; }
    }

    private readonly record struct AvailableLocalBindingKey(
        VariableDeclaratorSyntax VariableDeclarator,
        bool AllowErrorType,
        bool AllowInitializerBinding,
        bool AllowBindingFallback,
        bool AllowBoundInitializerBindingWithoutFallback);

    internal bool TryGetStableLocalDeclarationSymbol(
        VariableDeclaratorSyntax variableDeclarator,
        out LocalSymbol? localSymbol)
    {
        if (!IsLocalVariableDeclarator(variableDeclarator))
        {
            localSymbol = null;
            return false;
        }

        if (TryGetCachedBoundNode(variableDeclarator) is BoundVariableDeclarator cachedDeclarator &&
            BlockDeclarationBinder.IsCompleteLocalDeclarationType(cachedDeclarator.Local.Type))
        {
            localSymbol = cachedDeclarator.Local;
            return true;
        }

        if (TryBindLocalDeclarationForStableLocalSymbol(variableDeclarator, out localSymbol))
            return true;

        if (variableDeclarator.Initializer is null)
        {
            localSymbol = null;
            return false;
        }

        var interestRoot = GetInterestBindingRoot(variableDeclarator, includeExtendedExecutableRoots: true);
        if (interestRoot is null)
        {
            localSymbol = null;
            return false;
        }

        ClearCachedSemanticState(interestRoot);
        PrimeContextualFunctionExpressions(interestRoot);
        _ = BindContextualRootForSemanticQuery(interestRoot);

        if (TryGetCachedBoundNode(variableDeclarator) is BoundVariableDeclarator reboundDeclarator &&
            BlockDeclarationBinder.IsCompleteLocalDeclarationType(reboundDeclarator.Local.Type))
        {
            localSymbol = reboundDeclarator.Local;
            return true;
        }

        localSymbol = null;
        return false;
    }

    internal bool TryGetAvailableLocalDeclarationSymbol(
        VariableDeclaratorSyntax variableDeclarator,
        [NotNullWhen(true)] out LocalSymbol? localSymbol,
        bool allowErrorType = false,
        bool allowInitializerBinding = true,
        bool allowBindingFallback = true)
    {
        if (!IsLocalVariableDeclarator(variableDeclarator))
        {
            localSymbol = null;
            return false;
        }

        localSymbol = GetUsableLocal(TryGetCachedBoundNode(variableDeclarator), allowErrorType, allowInitializerBinding);
        return localSymbol is not null || TryBindLocalDeclarationForStableLocalSymbol(
            variableDeclarator, out localSymbol, allowErrorType, allowInitializerBinding, allowBindingFallback);
    }

    private static bool IsLocalVariableDeclarator(VariableDeclaratorSyntax variableDeclarator)
    {
        for (var node = variableDeclarator.Parent; node is not null; node = node.Parent)
        {
            if (node is LocalDeclarationStatementSyntax or UseDeclarationStatementSyntax)
                return true;
        }

        return false;
    }

    private bool TryBindLocalDeclarationForStableLocalSymbol(
        VariableDeclaratorSyntax variableDeclarator,
        [NotNullWhen(true)] out LocalSymbol? localSymbol,
        bool allowErrorType = false,
        bool allowInitializerBinding = true,
        bool allowBindingFallback = true,
        bool allowBoundInitializerBindingWithoutFallback = false)
    {
        var query = _availableLocalBindingQuery.Value ??= new AvailableLocalBindingQuery();
        var key = new AvailableLocalBindingKey(variableDeclarator, allowErrorType, allowInitializerBinding,
            allowBindingFallback, allowBoundInitializerBindingWithoutFallback);
        if (query.Failed?.Contains(key) == true || !query.Active.Add(key))
        {
            localSymbol = null;
            return false;
        }

        try
        {
            localSymbol = BindLocalDeclaration(key);
            // Only a nested miss can be observed again in the same query.
            if (localSymbol is null && query.Active.Count > 1)
                (query.Failed ??= new()).Add(key);
            return localSymbol is not null;
        }
        finally
        {
            query.Active.Remove(key);
            if (query.Active.Count == 0)
                _availableLocalBindingQuery.Value = null;
        }
    }

    private LocalSymbol? BindLocalDeclaration(AvailableLocalBindingKey key)
    {
        var variable = key.VariableDeclarator;
        if (key.AllowBindingFallback)
        {
            EnsureDeclarations();
            if (variable.FirstAncestorOrSelf<FunctionExpressionSyntax>() is { } function &&
                BindFunctionLocal(function, key) is { } contextual)
                return contextual;
        }

        var binder = GetBinderForIncrementalSemanticQuery(variable);
        if (TryGetNearestBlockBinder(binder, out var block))
        {
            var local = block.TryDeclareLocalSymbolShallow(variable, key.AllowInitializerBinding,
                allowBoundInitializerBinding: key.AllowBindingFallback || key.AllowBoundInitializerBindingWithoutFallback,
                ensurePrecedingDeclarations: key.AllowBindingFallback);
            if (local is not null && CanReturnLocalDeclarationSymbol(local.Type, key.AllowErrorType, key.AllowInitializerBinding))
                return local;
        }

        if (!key.AllowInitializerBinding || !key.AllowBindingFallback)
            return null;

        LocalSymbol? fallback = null;
        if (binder.BindDeclaredSymbol(variable) is LocalSymbol declared)
        {
            var hasErrors = declared.Type.ContainsErrorType();
            if (!hasErrors && !BlockDeclarationBinder.IsIncompleteGenericLocalType(declared.Type))
                return declared;
            if (key.AllowErrorType || !hasErrors)
                fallback = declared;
        }

        if (TryGetCachedBoundNode(variable) is BoundVariableDeclarator cached && !cached.Local.Type.ContainsErrorType())
        {
            if (!BlockDeclarationBinder.IsIncompleteGenericLocalType(cached.Local.Type))
                return cached.Local;
            fallback ??= cached.Local;
        }

        if (fallback is null)
            return null;
        if (variable.Initializer is not null && RebindLocalDeclaration(variable) is { } rebound)
            return rebound;

        return key.AllowErrorType ? GetCanonicalLocalDeclarationSymbol(variable, fallback) : null;
    }

    private LocalSymbol? BindFunctionLocal(FunctionExpressionSyntax function, AvailableLocalBindingKey key)
    {
        var root = GetFunctionExpressionRebindRoot(function);
        if (root.SyntaxTree?.GetRoot() is CompilationUnitSyntax unit)
            EnsureTopLevelFunctionDeclarations(unit);

        for (var attempt = 0; attempt < 2; attempt++)
        {
            PrimeContextualFunctionExpressions(root);
            var bound = BindContextualRootForSemanticQuery(root);
            if (TryFindBoundNodeBySyntax(bound, key.VariableDeclarator, out var node) &&
                GetUsableLocal(node, key.AllowErrorType, key.AllowInitializerBinding) is { } local)
                return local;

            if (TryGetCachedBoundNode(key.VariableDeclarator) is not BoundVariableDeclarator cached)
                return null;

            // Retry an incomplete cached declaration only when this query accepts its error state.
            var type = cached.Local.Type;
            var hasErrors = type.ContainsErrorType();
            if (hasErrors && !key.AllowErrorType)
                return null;
            if (!key.AllowInitializerBinding || (!hasErrors && !BlockDeclarationBinder.IsIncompleteGenericLocalType(type)))
                return cached.Local;
            if (attempt == 0)
                ClearCachedSemanticState(root);
        }

        return null;
    }

    private static bool TryGetNearestBlockBinder(
        Binder? binder,
        [NotNullWhen(true)] out BlockBinder? blockBinder)
    {
        for (var current = binder; current is not null; current = current.ParentBinder)
        {
            if (current is BlockBinder currentBlockBinder)
            {
                blockBinder = currentBlockBinder;
                return true;
            }
        }

        blockBinder = null;
        return false;
    }

    private LocalSymbol? RebindLocalDeclaration(VariableDeclaratorSyntax variable)
    {
        var root = GetInterestBindingRoot(variable, includeExtendedExecutableRoots: true);
        if (root is null)
            return null;

        ClearCachedSemanticState(root);
        var bound = BindContextualRootForSemanticQuery(root);
        var local = TryFindBoundNodeBySyntax(bound, variable, out var node) ? GetUsableLocal(node, false, true) : null;
        local ??= GetUsableLocal(TryGetCachedBoundNode(variable), false, true);
        return local is null ? null : GetCanonicalLocalDeclarationSymbol(variable, local);
    }

    private static LocalSymbol? GetUsableLocal(BoundNode? node, bool allowErrorType, bool allowInitializerBinding)
        => node is BoundVariableDeclarator declaration &&
           CanReturnLocalDeclarationSymbol(declaration.Local.Type, allowErrorType, allowInitializerBinding)
            ? declaration.Local
            : null;

    private LocalSymbol GetCanonicalLocalDeclarationSymbol(
        VariableDeclaratorSyntax variableDeclarator,
        LocalSymbol localSymbol)
    {
        var binderRoot = GetInterestBindingRoot(variableDeclarator, includeExtendedExecutableRoots: true)
            ?? (SyntaxNode)variableDeclarator;
        var binder = GetBinderForIncrementalSemanticQuery(binderRoot);
        return TryGetNearestBlockBinder(binder, out var blockBinder) &&
               blockBinder.TryGetDeclaredLocal(variableDeclarator, out var declaredLocal) &&
               (BlockDeclarationBinder.IsCompleteLocalDeclarationType(declaredLocal.Type) || !BlockDeclarationBinder.IsCompleteLocalDeclarationType(localSymbol.Type))
            ? declaredLocal
            : localSymbol;
    }

    private static bool CanReturnLocalDeclarationSymbol(
        TypeSymbol type,
        bool allowErrorType,
        bool allowInitializerBinding)
        => !allowInitializerBinding
            ? allowErrorType || !type.ContainsErrorType()
            : BlockDeclarationBinder.IsCompleteLocalDeclarationType(type);
}
