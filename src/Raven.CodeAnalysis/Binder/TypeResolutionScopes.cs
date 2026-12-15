using System.Collections.Generic;

namespace Raven.CodeAnalysis;

internal interface TypeResolutionScope : BinderLookupServices
{
    TypeResolutionScope? ParentTypeScope { get; }
    NamespaceSymbol? DeclaredNamespace { get; }
    IReadOnlyList<NamespaceOrTypeSymbol>? TypeScopeImports { get; }
    Symbol? ContainingSymbol { get; }
}

internal static class TypeResolutionScopes
{
    internal static NamespaceSymbol? CurrentNamespace(TypeResolutionScope scope)
    {
        for (TypeResolutionScope? current = scope; current is not null; current = current.ParentTypeScope)
        {
            if (current.DeclaredNamespace is { } declared)
                return declared;
        }

        return null;
    }

    internal static NamedTypeSymbol? FindSelfOwner(TypeResolutionScope scope)
    {
        for (TypeResolutionScope? current = scope; current is not null; current = current.ParentTypeScope)
        {
            var symbol = current.ContainingSymbol;
            if ((symbol as NamedTypeSymbol ?? symbol?.ContainingType) is { } owner)
                return owner;
        }

        return null;
    }

    internal static IReadOnlyList<NamespaceOrTypeSymbol> Collect(TypeResolutionScope scope)
    {
        var scopes = new List<NamespaceOrTypeSymbol>(8);
        Append(scope, scopes);
        return scopes;
    }

    private static void Append(TypeResolutionScope scope, List<NamespaceOrTypeSymbol> scopes)
    {
        // Imports run inward to outward. Only namespace declarations need an
        // unwind step, so ordinary block depth does not consume stack space.
        while (true)
        {
            if (scope.TypeScopeImports is { } imports)
            {
                var count = imports.Count;
                for (var i = 0; i < count; i++)
                {
                    if (imports[i] is { } imported)
                        AddDistinct(scopes, imported);
                }
            }

            var declared = scope.DeclaredNamespace;
            if (scope.ParentTypeScope is not { } parent)
            {
                if (declared is not null)
                    AddDistinct(scopes, declared);

                var compilation = scope.Compilation;
                if (compilation.IsSourceNamespaceLookupDeclarationCompletionSuppressed)
                {
                    foreach (var root in scope.SymbolLookup.EnumerateGlobalNamespaceRoots())
                        AddDistinct(scopes, root);
                }
                else
                {
                    AddDistinct(scopes, compilation.GlobalNamespace);
                }

                return;
            }

            if (declared is not null)
            {
                Append(parent, scopes);
                AddDistinct(scopes, declared);
                return;
            }

            scope = parent;
        }
    }

    private static void AddDistinct(List<NamespaceOrTypeSymbol> scopes, NamespaceOrTypeSymbol scope)
    {
        for (var i = 0; i < scopes.Count; i++)
        {
            if (ReferenceEquals(scopes[i], scope))
                return;
        }

        scopes.Add(scope);
    }
}
