using System.Collections.Generic;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal readonly record struct LocalInitializerBinding(TypeSymbol Type, BoundExpression? Initializer,
    object? ConstantValue, MethodSymbol? FunctionTarget, BoundAddressOfExpression? FixedAddress,
    LocalSymbol? PinnedLocal, bool ShouldDispose);

internal abstract partial class BlockDeclarationBinder
{
    protected readonly List<(LocalSymbol Local, int Depth)> _localsToDispose = new();

    protected abstract LocalInitializerBinding BindLocalInitializer(VariableDeclaratorSyntax variableDeclarator, VariableDeclarationSyntax decl);

    protected BoundVariableDeclarator BindLocalDeclaration(VariableDeclaratorSyntax syntax, bool declarationOnly = false)
    {
        var name = syntax.Identifier.ValueText;
        var declaration = (VariableDeclarationSyntax)syntax.Parent!;
        TryGetDeclaredLocal(syntax, out var existing);
        if (existing is not null && TryGetCachedBoundNode(syntax) is BoundVariableDeclarator cached &&
            SymbolEqualityComparer.Default.Equals(cached.Local, existing) && IsCompleteLocalDeclarationType(cached.Local.Type))
        {
            RegisterLocalForCurrentLookup(name, cached.Local);
            return cached;
        }

        if (declarationOnly)
        {
            if (existing is not null && IsCompleteLocalDeclarationType(existing.Type) && SemanticModel?.IsCollectingDiagnostics != true)
            {
                RegisterLocalForCurrentLookup(name, existing);
                return new BoundVariableDeclarator(existing, null);
            }

            if (TryGetSameLocalFromCurrentLookup(name, syntax, out var same) && IsCompleteLocalDeclarationType(same.Type))
            {
                RegisterLocalForCurrentLookup(name, same);
                return new BoundVariableDeclarator(same, null);
            }
        }

        var duplicate = false;
        if (_locals.TryGetValue(name, out var active) && active.Depth == _scopeDepth)
        {
            duplicate = !IsSameDeclaringSyntax(active.Symbol, syntax);
            if (!duplicate && declarationOnly)
                return new BoundVariableDeclarator(active.Symbol, null);
        }

        CheckLocalName(syntax, name, duplicate);
        var binding = BindLocalInitializer(syntax, declaration);
        LocalSymbol local;
        if (existing is not null && !ShouldUpgradeLocalDeclarationType(existing.Type, binding.Type))
        {
            local = existing;
            RegisterLocalForCurrentLookup(name, local);
        }
        else
        {
            var kind = declaration.BindingKeyword.Kind;
            local = binding.FunctionTarget is { } target
                ? CreateFunctionValueSymbol(syntax, name, kind == SyntaxKind.VarKeyword, binding.Type, target, existing is null)
                : CreateLocalSymbol(syntax, name, kind == SyntaxKind.VarKeyword, binding.Type,
                    kind == SyntaxKind.ConstKeyword, binding.ConstantValue, GetLocalScopedKind(declaration, binding.Type), existing is null);
            if (existing is not null)
                _declarationState.ReplaceDeclaredLocal(existing, local, syntax);
        }

        var bound = new BoundVariableDeclarator(local, binding.Initializer, binding.FixedAddress, binding.PinnedLocal);
        if (binding.ShouldDispose)
            _localsToDispose.Add((local, _scopeDepth));

        CacheBoundNode(syntax, bound);
        return bound;
    }

    private void CheckLocalName(VariableDeclaratorSyntax syntax, string name, bool duplicate)
    {
        if (duplicate || (_declarationState.TryGetDeclaredLocalInSameScope(name, syntax, out var other) &&
            !IsSameDeclaringSyntax(other, syntax)))
        {
            _diagnostics.ReportVariableAlreadyDefined(name, syntax.Identifier.GetLocation());
            return;
        }

        foreach (var candidate in LookupLocalDeclarationSymbols(name, includeTypeFields: true))
        {
            if (candidate is LocalSymbol or ParameterSymbol or FieldSymbol)
            {
                if (!IsSameDeclaringSyntax(candidate, syntax))
                    _diagnostics.ReportVariableShadowsPreviousDeclaration(name, syntax.Identifier.GetLocation());
                break;
            }
        }
    }

    private SourceFunctionValueSymbol CreateFunctionValueSymbol(VariableDeclaratorSyntax syntax, string name,
        bool isMutable, TypeSymbol type, MethodSymbol targetMethod, bool recordDeclaration)
    {
        var identifier = syntax.Identifier;
        SyntaxReference[] references = syntax.SyntaxTree is { } tree ? [new SyntaxReference(tree, identifier.Span)] : [];
        var symbol = new SourceFunctionValueSymbol(name, type, isMutable, _containingSymbol,
            _containingSymbol.ContainingType as NamedTypeSymbol, _containingSymbol.ContainingNamespace,
            [identifier.GetLocation()], references, targetMethod);
        RegisterLocalForCurrentLookup(name, symbol);
        if (recordDeclaration)
            OnLocalDeclared(symbol, syntax);
        return symbol;
    }
}
