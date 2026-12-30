using System;
using System.Collections.Generic;
using System.Diagnostics.CodeAnalysis;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal abstract partial class BlockDeclarationBinder
{
    protected readonly Dictionary<string, (LocalSymbol Symbol, int Depth)> _locals = new();
    protected int _scopeDepth;

    protected Symbol LookupShadowableParameter(ParameterSymbol parameter, IdentifierNameSyntax? usage)
    {
        if (!_locals.TryGetValue(parameter.Name, out var local))
            return parameter;

        // A later semantic query may already have registered this local.
        var declarations = local.Symbol.DeclaringSyntaxReferences;
        if (usage is not null && !declarations.IsDefaultOrEmpty && declarations[0].Span.Start > usage.Span.Start)
            return parameter;

        return local.Symbol;
    }

    protected abstract IEnumerable<Symbol> LookupLocalDeclarationSymbols(string name, bool includeTypeFields);
    protected abstract TypeInfo? GetAvailableInitializerInfo(ExpressionSyntax initializer);
    protected abstract IDisposable EnterInitializerQuery();
    protected abstract TypeSymbol ValidateLocalType(TypeSymbol type, Location location);

    internal LocalSymbol? TryDeclareLocalSymbolShallow(
        VariableDeclaratorSyntax variableDeclarator,
        bool allowInitializerBinding = true,
        bool allowBoundInitializerBinding = true,
        bool ensurePrecedingDeclarations = true)
    {
        if (variableDeclarator.Parent is not VariableDeclarationSyntax declaration)
            return null;

        var identifier = variableDeclarator.Identifier;
        if (identifier.IsMissing || identifier.Text == "_")
            return null;

        if (ensurePrecedingDeclarations)
            EnsurePrecedingStatementDeclarations(variableDeclarator);

        var name = identifier.ValueText;
        if (TryGetDeclaredLocal(variableDeclarator, out var existing) &&
            (!allowInitializerBinding || IsCompleteLocalDeclarationType(existing.Type)))
        {
            RegisterLocalForCurrentLookup(name, existing);
            return existing;
        }

        if (TryGetSameLocalFromCurrentLookup(name, variableDeclarator, out var same) &&
            (!allowInitializerBinding || IsCompleteLocalDeclarationType(same.Type)))
        {
            RegisterLocalForCurrentLookup(name, same);
            OnLocalDeclared(same, variableDeclarator);
            return same;
        }

        var kind = declaration.BindingKeyword.Kind;
        // A new constant needs initializer evaluation before its symbol can be published.
        if (declaration.Parent is not UseDeclarationStatementSyntax &&
            !BlockDeclarationSyntax.IsDeclarationBindingKeyword(kind))
            return null;

        var type = ResolveShallowType(variableDeclarator, allowInitializerBinding, allowBoundInitializerBinding);
        if (type is null)
        {
            if (allowInitializerBinding)
                return null;
            type = ((TypeSyntaxLookupServices)BindingRuntime).ErrorTypeSymbol;
        }

        var upgrade = existing is not null && ShouldUpgradeLocalDeclarationType(existing.Type, type);
        var local = CreateLocalSymbol(variableDeclarator, name, kind == SyntaxKind.VarKeyword, type,
            scopedKind: GetLocalScopedKind(declaration, type), recordDeclaration: !upgrade);
        if (upgrade)
            _declarationState.ReplaceDeclaredLocal(existing!, local, variableDeclarator);
        return local;
    }

    private TypeSymbol? ResolveShallowType(VariableDeclaratorSyntax declarator, bool allowInitializer, bool allowBound)
    {
        if (declarator.TypeAnnotation?.Type is { } annotation)
        {
            var result = BindTypeSyntax(annotation);
            if (!result.Success || result.ResolvedType is not { } declared)
                return ((TypeSyntaxLookupServices)BindingRuntime).ErrorTypeSymbol;
            return declared.TypeKind == TypeKind.Error ? declared : ValidateLocalType(declared, annotation.GetLocation());
        }

        if (declarator.Initializer?.Value is not { } initializer)
            return null;

        if (!allowInitializer)
        {
            foreach (var node in initializer.DescendantNodesAndSelf())
            {
                if (node is InvocationExpressionSyntax or FunctionExpressionSyntax)
                    return null;
            }
        }
        else if (initializer is InvocationExpressionSyntax { Expression: GenericNameSyntax generic, Initializer: null } call &&
                 call.ArgumentList.Arguments.Count == 0 && TryResolveConstructor(generic) is { } constructed)
        {
            return constructed;
        }

        var info = GetAvailableInitializerInfo(initializer);
        if (NormalizeInitializerType(info?.Type ?? info?.ConvertedType, initializer) is { } available)
            return available;

        if (allowInitializer && allowBound)
        {
            foreach (var node in initializer.DescendantNodesAndSelf())
            {
                if (node is not InvocationExpressionSyntax)
                    continue;

                using var scope = EnterInitializerQuery();
                var bound = BindExpression(initializer);
                return NormalizeInitializerType(bound.Type ?? bound.GetConvertedType(), initializer);
            }
        }

        return null;
    }

    private TypeSymbol? TryResolveConstructor(GenericNameSyntax generic)
    {
        foreach (var symbol in LookupSymbols(generic.Identifier.ValueText))
        {
            if (symbol is MethodSymbol)
                return null;
        }

        var result = BindTypeSyntax(generic);
        if (!result.Success || result.ResolvedType is not { } type ||
            type.TypeKind == TypeKind.Error || IsIncompleteGenericLocalType(type))
            return null;

        return ValidateLocalType(type, generic.GetLocation());
    }

    private TypeSymbol? NormalizeInitializerType(TypeSymbol? type, ExpressionSyntax initializer)
        => type is null || type.TypeKind == TypeKind.Error
            ? null
            : ValidateLocalType(TypeSymbolNormalization.NormalizeForInference(type), initializer.GetLocation());

    protected static ScopedKind GetLocalScopedKind(VariableDeclarationSyntax declaration, TypeSymbol type)
    {
        if (!declaration.ScopedKeyword.IsKind(SyntaxKind.ScopedKeyword))
            return ScopedKind.None;

        return type is RefTypeSymbol ? ScopedKind.ScopedRef : ScopedKind.ScopedValue;
    }

    protected bool TryGetSameLocalFromCurrentLookup(string name, VariableDeclaratorSyntax declarator,
        [NotNullWhen(true)] out LocalSymbol? local)
    {
        foreach (var symbol in LookupLocalDeclarationSymbols(name, includeTypeFields: false))
        {
            if (symbol is LocalSymbol candidate && IsSameDeclaringSyntax(candidate, declarator))
            {
                local = candidate;
                return true;
            }
        }

        local = null;
        return false;
    }

    protected static bool IsSameDeclaringSyntax(Symbol symbol, VariableDeclaratorSyntax declarator)
    {
        foreach (var reference in symbol.DeclaringSyntaxReferences)
        {
            if (reference.SyntaxTree == declarator.SyntaxTree &&
                (reference.Span == declarator.Span || reference.Span == declarator.Identifier.Span))
                return true;
        }

        return false;
    }

    protected SourceLocalSymbol CreateLocalSymbol(SyntaxNode declaringSyntax, string name, bool isMutable,
        TypeSymbol type, bool isConst = false, object? constantValue = null,
        ScopedKind scopedKind = ScopedKind.None, bool recordDeclaration = true)
    {
        var location = declaringSyntax is VariableDeclaratorSyntax variable
            ? variable.Identifier.GetLocation() : declaringSyntax.GetLocation();
        var symbol = new SourceLocalSymbol(name, type, isMutable, _containingSymbol,
            _containingSymbol.ContainingType as NamedTypeSymbol, _containingSymbol.ContainingNamespace,
            [location], GetDeclaringSyntaxReferences(declaringSyntax), isConst, constantValue, scopedKind);
        RegisterLocalForCurrentLookup(name, symbol);
        if (recordDeclaration)
            OnLocalDeclared(symbol, declaringSyntax);
        return symbol;
    }

    protected static SyntaxReference[] GetDeclaringSyntaxReferences(SyntaxNode syntax)
        => syntax.SyntaxTree is null ? [] : [syntax.GetReference()];

    protected void RegisterLocalForCurrentLookup(string name, LocalSymbol local)
    {
        if (_activeScope is { } scope && scope.Depth == _scopeDepth)
        {
            if (!_locals.TryGetValue(name, out var prior) || prior.Depth != _scopeDepth)
                (scope.Locals ??= new()).Add((name, prior.Symbol, prior.Depth));
        }
        _locals[name] = (local, _scopeDepth);
    }

    protected virtual void OnLocalDeclared(LocalSymbol local, SyntaxNode declaringSyntax)
        => _declarationState.AddDeclaredLocal(local, declaringSyntax);
}
