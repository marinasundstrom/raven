using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Tests.Symbols;

using static Raven.CodeAnalysis.Tests.Semantics.UnionCaseLookupTests;
using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

using Cases = Raven.CodeAnalysis.UnionCaseLookup;
using GlobalScope = Raven.CodeAnalysis.GlobalBinder;
using ImportScope = Raven.CodeAnalysis.ImportBinder;
using NamespaceScope = Raven.CodeAnalysis.NamespaceBinder;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public sealed class ImportBinderTests
{
    [Theory]
    [InlineData(true, true)]
    [InlineData(true, false)]
    [InlineData(false, true)]
    [InlineData(false, false)]
    public void OnlyPromotionRequiresBothNamespaceOptions(bool members, bool imports)
    {
        var runtime = GlobalBinderTests.CreateRuntime(false);
        var options = new CompilationOptions(OutputKind.DynamicallyLinkedLibrary)
            .WithAllowNamespaceMembers(members).WithAllowNamespaceMemberImports(imports);
        Set(runtime, "get_Options", options);
        if (members && imports)
            Set(runtime, "get_NamespaceLookup", Make<NamespaceLookupServices>(SymbolKind.Assembly, "Lookup"));
        Set(runtime, "GetTypeByMetadataName", null);
        Set(runtime, "DeclareIndexedSourceType", null);
        var root = new GlobalScope(Compilation.Create("Imports"), runtime);
        var scope = Make<NamespaceSymbol>(SymbolKind.Namespace, "Tools");
        Set(scope, "get_ContainingAssembly", null);
        Set(scope, "LookupType", null);
        var container = new NamespaceMemberLookupTests.Container(scope, "Helpers", true);
        var widget = Named("Lib", "Widget");
        var field = new SourceFieldSymbol("Answer", widget, true, false, false, null, container, container, scope, [], []);
        Set(scope, "GetMembers", new Func<object?[]?, object?>(args =>
            args is { Length: 0 } ? ImmutableArray.Create<Symbol>(container) : ImmutableArray<Symbol>.Empty));
        var binder = new ImportScope(root, [scope], [widget], new Dictionary<string, IReadOnlyList<AliasSymbol>>());

        Assert.Same(widget, binder.LookupType("Widget"));
        Assert.Same(binder.GetImportedNamespacesOrTypeScopes(), binder.TypeScopeImports);
        if (members && imports)
            Assert.Same(field, Assert.Single(binder.LookupSymbols("Answer")));
        else
            Assert.Empty(binder.LookupSymbols("Answer"));
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void AliasWinsWithoutOpeningOtherScopes(bool typeAlias)
    {
        var root = new GlobalScope(Compilation.Create("Imports"), GlobalBinderTests.CreateRuntime(false));
        var scope = Make<NamespaceSymbol>(SymbolKind.Namespace, "Example");
        Symbol target = typeAlias ? Named("Lib", "Example.Item") : scope;
        var alias = AliasSymbolFactory.Create("Local", target);
        var aliases = new Dictionary<string, IReadOnlyList<AliasSymbol>> { ["Local"] = [alias] };
        var binder = new ImportScope(root, [scope], [], aliases);

        Assert.Same(aliases, binder.GetAliases());
        Assert.Same(alias, binder.LookupSymbol("Local"));
        Assert.Same(alias, binder.LookupLocalSymbol("Local"));
        Assert.Same(typeAlias ? alias : null, binder.LookupType("Local"));
        Assert.Same(typeAlias ? null : alias, binder.LookupNamespace("Local"));
    }

    [Fact]
    public void NestedScopesOpenWildcardUnionsAndExplicitCasesOnly()
    {
        var root = new GlobalScope(Compilation.Create("Imports"), GlobalBinderTests.CreateRuntime(false));
        var wildcard = Case();
        var direct = Case();
        var imports = new ImportScope(root, [Carrier(wildcard)], [Carrier(Case("Hidden")), direct],
            new Dictionary<string, IReadOnlyList<AliasSymbol>>());
        var child = new NamespaceScope(imports, Make<NamespaceSymbol>(SymbolKind.Namespace, "Nested"));

        Assert.Null(Cases.FindFirst(child, null, "Hidden", null));
        Assert.Same(wildcard, Cases.FindFirst(child, null, "Ok", 0));
        var pair = Cases.FindAmbiguity(child, null, "Ok", null);
        Assert.Same(wildcard, pair?.First);
        Assert.Same(direct, pair?.Second);
    }

    [Fact]
    public void DeclarationListsNearestImportsBeforeEnclosingNamespaceAndGlobalMembers()
    {
        var root = new GlobalScope(Compilation.Create("Imports"), GlobalBinderTests.CreateRuntime(false));
        var global = Make<Symbol>(SymbolKind.Field, "Global");
        Set(global, "get_UnderlyingSymbol", global);
        Assert.IsType<SourceNamespaceSymbol>(root.DeclaredNamespace).AddMember(global);
        var outer = Named("Lib", "Outer");
        var inner = Named("Lib", "Inner");
        var nested = Make<NamespaceSymbol>(SymbolKind.Namespace, "Nested");
        var local = Named("Source", "Local");
        var hidden = Make<Symbol>(SymbolKind.Field, "Hidden");
        var imported = Make<NamespaceSymbol>(SymbolKind.Namespace, "Tools");
        var current = Make<NamespaceSymbol>(SymbolKind.Namespace, "Current");
        Set(imported, "GetMembers", ImmutableArray.Create<Symbol>(hidden, nested));
        Set(current, "get_IsGlobalNamespace", false);
        Set(current, "GetMembers", ImmutableArray.Create<Symbol>(local, hidden));
        var aliases = new Dictionary<string, IReadOnlyList<AliasSymbol>>();
        var parent = new ImportScope(root, [], [outer], aliases);
        var child = new ImportScope(parent, [imported], [inner], aliases);
        var binder = new NamespaceScope(child, current);

        Assert.Collection(binder.LookupAvailableSymbols(),
            symbol => Assert.Same(inner, symbol),
            symbol => Assert.Same(nested, symbol),
            symbol => Assert.Same(outer, symbol),
            symbol => Assert.Same(local, symbol),
            symbol => Assert.Same(global, symbol));
        Assert.Same(global, Assert.Single(root.LookupAvailableSymbols()));
    }

    [Fact]
    public void FirstExplicitImportDoesNotEnumerateWildcardScopes()
    {
        var root = new GlobalScope(Compilation.Create("Imports"), GlobalBinderTests.CreateRuntime(false));
        var first = Named("Lib", "First");
        var unopened = Make<NamespaceSymbol>(SymbolKind.Namespace, "Tools");
        var binder = new ImportScope(root, [unopened], [first], new Dictionary<string, IReadOnlyList<AliasSymbol>>());

        Assert.Same(first, binder.LookupAvailableSymbols().First());
    }
}
