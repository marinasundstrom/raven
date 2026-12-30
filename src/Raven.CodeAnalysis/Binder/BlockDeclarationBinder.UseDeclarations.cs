using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal abstract partial class BlockDeclarationBinder
{
    protected abstract UseDisposalServices DisposalServices { get; }
    protected abstract AsyncReturnTypeServices AsyncReturns { get; }

    private MethodSymbol? FindUseOwner()
    {
        for (Binder? current = this; current is not null; current = current.ParentBinder)
        {
            if (current.ContainingSymbol is MethodSymbol owner)
                return owner;
        }
        return null;
    }

    private bool ValidateUseTarget(VariableDeclaratorSyntax syntax, TypeSymbol? initializerType, TypeSymbol type)
    {
        var services = DisposalServices;
        var owner = FindUseOwner();
        var preferAsync = owner?.IsAsync == true;
        if (services.DisposalContract is { UseExceptionHandling: false } contract &&
            UseRequiresSuspensionCleanup(syntax, owner, contract.AllowAsyncScopeExitCleanup))
            _diagnostics.Report(Targets.TargetDiagnostics.UnsupportedScopeExitCleanup(syntax.GetLocation()));

        TypeSymbol? invalid = null;
        if (initializerType is { TypeKind: not TypeKind.Error } && !IsValidUseTarget(services, initializerType, preferAsync))
            invalid = initializerType;
        else if (type.TypeKind != TypeKind.Error && !ReferenceEquals(initializerType, type) && !IsValidUseTarget(services, type, preferAsync))
            invalid = type;

        if (invalid is null)
            return true;

        _diagnostics.ReportCannotConvertFromTypeToType(
            invalid.ToDisplayStringKeywordAware(SymbolDisplayFormat.MinimallyQualifiedFormat),
            UseDisposalUtilities.GetExpectedUseTargetDisplay(services, preferAsync),
            syntax.Identifier.GetLocation());
        return false;
    }

    private static bool IsValidUseTarget(UseDisposalServices services, TypeSymbol type, bool preferAsync)
        => !type.IsNullable && UseDisposalUtilities.SupportsUseDisposal(services, type, preferAsync);

    private bool UseRequiresSuspensionCleanup(SyntaxNode declaration, MethodSymbol? owner, bool allowAsync)
    {
        if (!allowAsync && owner is { IsAsync: true })
            return true;

        if (allowAsync && _containingSymbol is MethodSymbol { IsAsync: true } method &&
            AsyncReturnTypeUtilities.TryGetRuntimeIterator(AsyncReturns, method.ReturnType, out _, out _))
            return false;

        if (owner is SourceLambdaSymbol { IsIterator: true } or SourceMethodSymbol { IsIterator: true })
            return true;

        // A query may bind a declaration before the method has been classified as an iterator.
        foreach (var ancestor in declaration.Ancestors())
        {
            if (ancestor is not (MethodDeclarationSyntax or FunctionStatementSyntax or FunctionExpressionSyntax or AccessorDeclarationSyntax))
                continue;
            foreach (var child in ancestor.ChildNodes())
            {
                if (Compilation.ContainsYieldOutsideNestedFunctions(child))
                    return true;
            }
            break;
        }
        return false;
    }

    protected void RegisterCachedLocals(BoundStatement statement)
    {
        if (statement is BoundLocalDeclarationStatement locals)
            RegisterCachedGroup(locals);
        else if (statement is BoundBlockStatement { IntroduceILScope: false } mixed)
        {
            foreach (var child in mixed.Statements)
            {
                if (child is BoundLocalDeclarationStatement group)
                    RegisterCachedGroup(group);
            }
        }
    }

    private void RegisterCachedGroup(BoundLocalDeclarationStatement statement)
    {
        var preferAsync = statement.IsUsing && FindUseOwner()?.IsAsync == true;
        foreach (var declarator in statement.Declarators)
        {
            var local = declarator.Local;
            RegisterLocalForCurrentLookup(local.Name, local);
            if (statement.IsUsing && declarator.FixedAddressInitializer is null &&
                !IsRegisteredForDisposal(local) && IsValidUseTarget(DisposalServices, local.Type, preferAsync))
            {
                _localsToDispose.Add((local, _scopeDepth));
            }
        }
    }

    private bool IsRegisteredForDisposal(LocalSymbol local)
    {
        foreach (var entry in _localsToDispose)
        {
            if (entry.Depth == _scopeDepth && SymbolEqualityComparer.Default.Equals(entry.Local, local))
                return true;
        }
        return false;
    }
}
