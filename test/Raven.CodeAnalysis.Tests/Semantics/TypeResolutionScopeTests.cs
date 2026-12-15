using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

using Scope = Raven.CodeAnalysis.TypeResolutionScope;
using Scopes = Raven.CodeAnalysis.TypeResolutionScopes;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public sealed class TypeResolutionScopeTests
{
    [Fact]
    public void ImportsPrecedeRootAndNamespaceDeclarationsWithoutMergingDistinctIdentities()
    {
        var global = Namespace("Global");
        var root = Root(global);
        var outer = Namespace("Outer");
        var inner = Namespace("Inner");
        var first = Namespace("SameName");
        var second = Namespace("SameName");
        var type = Named("Library", "Static");
        var ancestor = Frame(root, outer, [second, type, first]);
        var leaf = Frame(ancestor, inner, [first, type, first]);
        var scopes = Scopes.Collect(leaf);
        AssertOrder(scopes, first, type, second, global, outer, inner);
        Assert.Same(inner, Scopes.CurrentNamespace(leaf));
    }

    [Fact]
    public void EachQuerySeesCurrentImportsAndCompletionState()
    {
        var global = Namespace("Global");
        var root = Root(global);
        var compilation = root.Compilation;
        var source = new SourceNamespaceSymbol("", Make<Symbol>(SymbolKind.Assembly, "Source"), null, [], []);
        var reference = Namespace("Reference");
        var assembly = Make<AssemblySymbol>(SymbolKind.Assembly, "Library");
        Set(assembly, "get_GlobalNamespace", reference);
        Set(compilation, "get_SourceGlobalNamespace", source);
        Set(compilation, "get_ReferencedAssemblySymbols", ImmutableArray.Create(assembly));
        Set(root, "get_SymbolLookup", new CompilationSymbolLookup(compilation));
        Set(root, "get_DeclaredNamespace", source);
        var imports = new List<NamespaceOrTypeSymbol> { source };
        var leaf = Frame(root, imports: imports);
        var before = Scopes.Collect(leaf);
        var added = Namespace("Added");
        imports.Add(added);
        Set(compilation, "get_IsSourceNamespaceLookupDeclarationCompletionSuppressed", true);
        var during = Scopes.Collect(leaf);
        Set(compilation, "get_IsSourceNamespaceLookupDeclarationCompletionSuppressed", false);
        var after = Scopes.Collect(leaf);
        AssertOrder(before, source, global);
        AssertOrder(during, source, added, reference);
        AssertOrder(after, source, added, global);
    }

    [Fact]
    public void DeepBlockChainReadsEachFrameOnce()
    {
        var global = Namespace("Global");
        var declared = Namespace("Declared");
        var scope = Frame(Root(global), declared);
        for (var i = 0; i < 1024; i++)
        {
            scope = Frame(scope);
            ((IdentityProxy)scope).ReadOnce.UnionWith(["get_ParentTypeScope", "get_DeclaredNamespace", "get_TypeScopeImports"]);
        }

        AssertOrder(Scopes.Collect(scope), global, declared);
    }

    [Fact]
    public void NamespaceLookupStopsAtNearestDeclaration()
    {
        var declaration = Namespace("Nearest");
        var owner = Frame(null, declaration);
        ((IdentityProxy)owner).Values.Remove("get_ParentTypeScope");
        Assert.Same(declaration, Scopes.CurrentNamespace(Frame(Frame(owner))));
        Assert.Null(Scopes.CurrentNamespace(Frame(null)));
    }

    [Theory, Trait("Layer", "binding")]
    [InlineData(true)]
    [InlineData(false)]
    public void SelfOwnerUsesTheNearestTypeOrContainingType(bool throughMethod)
    {
        var owner = Named("Library", "Owner");
        var method = Make<MethodSymbol>(SymbolKind.Method, "Method");
        Set(method, "get_ContainingType", owner);
        var current = Frame(null);
        Set(current, "get_ContainingSymbol", throughMethod ? method : owner);
        ((IdentityProxy)current).ReadOnce.Add("get_ContainingSymbol");
        ((IdentityProxy)current).Values.Remove("get_ParentTypeScope");
        Assert.Same(owner, Scopes.FindSelfOwner(Frame(current)));
        Assert.Null(Scopes.FindSelfOwner(Frame(null)));
    }

    private static NamespaceSymbol Namespace(string name) => Make<NamespaceSymbol>(SymbolKind.Namespace, name);

    private static Scope Root(NamespaceSymbol global)
    {
        var compilation = Make<CompilationLookupServices>(SymbolKind.Assembly, "Compilation");
        Set(compilation, "get_GlobalNamespace", global);
        Set(compilation, "get_IsSourceNamespaceLookupDeclarationCompletionSuppressed", false);
        var root = Frame(null);
        Set(root, "get_Compilation", compilation);
        return root;
    }

    private static Scope Frame(Scope? parent, NamespaceSymbol? declared = null, IReadOnlyList<NamespaceOrTypeSymbol>? imports = null)
    {
        var scope = Make<Scope>(SymbolKind.Namespace, "Scope");
        Set(scope, "get_ParentTypeScope", parent);
        Set(scope, "get_DeclaredNamespace", declared);
        Set(scope, "get_TypeScopeImports", imports);
        Set(scope, "get_ContainingSymbol", null);
        return scope;
    }

    private static void AssertOrder(IReadOnlyList<NamespaceOrTypeSymbol> scopes, params NamespaceOrTypeSymbol[] expected)
    {
        Assert.Equal(expected.Length, scopes.Count);
        for (var i = 0; i < expected.Length; i++)
            Assert.Same(expected[i], scopes[i]);
    }
}
