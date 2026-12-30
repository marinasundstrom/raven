using System.Collections.Generic;
using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis;

internal static class BlockLookup
{
    // Keep lexical and alias precedence. Only prefer the nongeneric spelling
    // within the first type's own family, regardless of metadata order.
    internal static Symbol? Preferred(IEnumerable<Symbol> symbols)
    {
        using var candidates = symbols.GetEnumerator();
        if (!candidates.MoveNext())
            return null;

        var first = candidates.Current;
        if (first is not NamedTypeSymbol { Arity: > 0 } || first.IsAlias)
            return first;

        while (candidates.MoveNext())
        {
            if (candidates.Current is NamedTypeSymbol { Arity: 0 } candidate &&
                SymbolEqualityComparer.Default.Equals(candidate.ContainingSymbol, first.ContainingSymbol))
                return candidate;
        }
        return first;
    }

    internal static bool IncludesNamespaceMembers(Compilation compilation)
        => compilation.Options.AllowNamespaceMembers && compilation.Options.AllowNamespaceMemberImports;

    internal static TypeSymbol? ScopedType(Binder scope, string name)
    {
        for (Binder? current = scope; current is not null; current = current.ParentBinder)
        {
            if (current is BlockBinder block && block.LocalTypeNamed(name) is { } local)
                return local;

            switch (current)
            {
                case FunctionExpressionBinder { ContainingSymbol: MethodSymbol lambda }:
                    if (Parameter(lambda.TypeParameters, name) is { } lambdaParameter)
                        return lambdaParameter;
                    break;
                case MethodBinder method:
                    if (Parameter(method.GetMethodSymbol().TypeParameters, name) is { } methodParameter)
                        return methodParameter;
                    break;
                case TypeDeclarationBinder type:
                    var owner = type.ContainingSymbol;
                    if (Parameter(owner.TypeParameters, name) is { } typeParameter)
                        return typeParameter;
                    if (TypeParameterScope.BlocksContainingParameters(owner))
                        return null;
                    break;
            }
        }
        return null;
    }

    private static TypeParameterSymbol? Parameter(ImmutableArray<TypeParameterSymbol> parameters, string name)
    {
        foreach (var parameter in parameters)
            if (parameter.Name == name)
                return parameter;

        return null;
    }

    internal static bool IsNamespaceMember(Binder scope, FunctionStatementSyntax function)
        => function.Parent is GlobalStatementSyntax global &&
            Compilation.IsTopLevelFunctionMember(global) && !scope.Compilation.IsFileScopeLocalFunction(global);

    internal static Symbol? CaptureBoundary(Binder scope, Symbol owner)
    {
        if (owner is MacroDeclarationSymbol)
            return owner;
        if (owner is not MethodSymbol method)
            return null;

        var references = method.DeclaringSyntaxReferences;
        if (references.IsDefaultOrEmpty)
            return null;

        foreach (var reference in references)
            if (reference.GetSyntax() is FunctionStatementSyntax function &&
                (IsStatic(function) || IsNamespaceMember(scope, function)))
                return owner;

        return null;
    }

    // Declaration lookup walks function declarations. Ordinary lookup checks
    // the owner of each block without forcing a function declaration to bind.
    internal static bool LeavesBody(Binder current, Symbol owner, bool declarations) => current switch
    {
        TopLevelBinder or FunctionExpressionBinder => true,
        MethodBinder method => !SymbolEqualityComparer.Default.Equals(method.GetMethodSymbol(), owner),
        MacroBinder macro => !SymbolEqualityComparer.Default.Equals(macro.GetMacroSymbol(), owner),
        FunctionBinder function when declarations => !SymbolEqualityComparer.Default.Equals(function.GetMethodSymbol(), owner),
        BlockBinder block when !declarations => !SymbolEqualityComparer.Default.Equals(block.ContainingSymbol, owner),
        _ => false
    };

    internal static bool IsStaticLocal(Symbol symbol)
    {
        foreach (var reference in symbol.DeclaringSyntaxReferences)
            if (reference.GetSyntax() is FunctionStatementSyntax function && IsStatic(function))
                return true;

        return false;
    }

    private static bool IsStatic(FunctionStatementSyntax function)
    {
        foreach (var modifier in function.Modifiers)
            if (modifier.Kind == SyntaxKind.StaticKeyword)
                return true;

        return false;
    }

    internal static bool IsLexicalFunction(Binder scope, Symbol symbol)
    {
        if (symbol is not MethodSymbol)
            return false;

        foreach (var reference in symbol.DeclaringSyntaxReferences)
            if (reference.GetSyntax() is FunctionStatementSyntax function && !IsNamespaceMember(scope, function))
                return true;

        return false;
    }
}
