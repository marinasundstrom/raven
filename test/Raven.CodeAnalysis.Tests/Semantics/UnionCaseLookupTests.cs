using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Semantics;

[Trait("Target", "Shared")]
public sealed class UnionCaseLookupTests
{
    private sealed record Scope(UnionCaseScope? ParentScope) : UnionCaseScope;

    private sealed class Imports(UnionCaseScope? parent = null) : UnionCaseImports
    {
        public UnionCaseScope? ParentScope => parent;
        public NamespaceOrTypeSymbol[] Scopes { get; init; } = [];
        public TypeSymbol[] Types { get; init; } = [];
        public Dictionary<string, IReadOnlyList<AliasSymbol>> Aliases { get; } = new();
        public TypeSymbol? Resolved { get; init; }

        public IReadOnlyList<NamespaceOrTypeSymbol> GetImportedNamespacesOrTypeScopes() => Scopes;
        public IReadOnlyList<TypeSymbol> GetImportedTypes() => Types;
        public IReadOnlyDictionary<string, IReadOnlyList<AliasSymbol>> GetAliases() => Aliases;
        public TypeSymbol? ResolveTypeFromNamespaceName(NamespaceSymbol scope) => Resolved;
    }

    private static UnionCaseTypeSymbol Case(string name = "Ok", int arity = 0)
    {
        var item = Make<UnionCaseTypeSymbol>(SymbolKind.Type, name, TypeKind.Class);
        Set(item, "get_IsUnionCase", true);
        Set(item, "get_Arity", arity);
        return item;
    }

    private static UnionSymbol Carrier(params UnionCaseTypeSymbol[] items)
    {
        var carrier = Make<UnionSymbol>(SymbolKind.Type, "Choice", TypeKind.Class);
        Set(carrier, "get_IsUnion", true);
        Set(carrier, "get_IsUnionCase", false);
        Set(carrier, "get_DeclaredCaseTypes", items.ToImmutableArray());
        return carrier;
    }

    [Fact]
    public void LexicalCasesPrecedeNearestImportsAndProjectedDuplicatesKeepFirstInstance()
    {
        var local = Case();
        var projected = Case();
        Set(projected, "get_OriginalDefinition", local);
        var outer = Case();
        var owner = Carrier(local);
        Set(owner, "get_ContainingType", Carrier(outer));
        var method = Make<MethodSymbol>(SymbolKind.Method, "Read");
        Set(method, "get_ContainingType", owner);
        var near = Case();
        var far = Case();
        var parent = new Imports { Types = [far] };
        var imports = new Imports(new Scope(parent)) { Scopes = [Carrier(projected, near)], Types = [near] };
        imports.Aliases["Ok"] = [AliasSymbolFactory.Create("Ok", projected)];

        var found = UnionCaseLookup.Find(imports, method, "Ok", null);

        Assert.Collection(found, x => Assert.Same(local, x), x => Assert.Same(outer, x),
            x => Assert.Same(near, x), x => Assert.Same(far, x));
    }

    [Fact]
    public void OnlyWildcardImportsOpenCarrierCasesIncludingNamespaceNamedCarriers()
    {
        var item = Case();
        var carrier = Carrier(item);
        var direct = new Imports { Types = [carrier] };
        direct.Aliases["Ok"] = [AliasSymbolFactory.Create("Ok", carrier)];
        Assert.Empty(UnionCaseLookup.Find(direct, null, "Ok", null));
        var ns = Make<NamespaceSymbol>(SymbolKind.Namespace, "Choice");
        var wildcard = new Imports { Scopes = [ns], Resolved = carrier };
        Assert.Same(item, Assert.Single(UnionCaseLookup.Find(wildcard, null, "Ok", null)));
    }

    [Fact]
    public void AliasMatchesItsOwnNameAndAppliesArityToUnderlyingCase()
    {
        var item = Case("Success", 1);
        var imports = new Imports { Scopes = [Carrier(Case())], Types = [Case()] };
        imports.Aliases["Ok"] = [AliasSymbolFactory.Create("Ok", item)];
        Assert.Same(item, Assert.Single(UnionCaseLookup.Find(imports, null, "Ok", 1)));
        Assert.Empty(UnionCaseLookup.Find(imports, null, "Success", null));
        Assert.Empty(UnionCaseLookup.Find(imports, null, "ok", null));
        Assert.Empty(UnionCaseLookup.Find(imports, null, "Ok", 2));
    }

    [Fact]
    public void MissingDefinitionsPreserveAmbiguityButNotRepeatedInstances()
    {
        var first = Case();
        var second = Case();
        Set(first, "get_OriginalDefinition", null);
        Set(second, "get_OriginalDefinition", null);
        var imports = new Imports { Types = [first, second, first] };
        Assert.Collection(UnionCaseLookup.Find(imports, null, "Ok", null),
            x => Assert.Same(first, x), x => Assert.Same(second, x));
    }

    [Fact]
    public void MissDoesNotClassifyUnrelatedTypesOrOpenUnrelatedAliases()
    {
        var other = Make<NamedTypeSymbol>(SymbolKind.Type, "Other", TypeKind.Class);
        var imports = new Imports { Types = [other] };
        imports.Aliases["Other"] = [Make<AliasSymbol>(SymbolKind.Type, "Other")];
        Assert.Empty(UnionCaseLookup.Find(imports, null, "Ok", null));
    }
}
