using Raven.CodeAnalysis.Tests;
using Raven.CodeAnalysis.Tests.Symbols;

namespace Raven.CodeAnalysis.Semantics.Binding;

[Trait("Target", "Shared")]
public sealed class BinderScopeContractTests
{
    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void ScopeLookupPreservesOrderIdentityAndParentOwnership(bool suppressed)
    {
        var compilation = Compilation.Create("ScopeContracts", [], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        _ = compilation.GetSpecialType(SpecialType.System_String);
        using var suppression = suppressed ? compilation.SuppressSourceNamespaceLookupDeclarationCompletion() : null;
        var imported = MetadataSymbolFixture.Make<NamespaceSymbol>(SymbolKind.Namespace, "SameName");
        var current = MetadataSymbolFixture.Make<NamespaceSymbol>(SymbolKind.Namespace, "SameName");
        var parentScopes = new List<NamespaceOrTypeSymbol> { imported };
        var parent = new ScopeSourceBinder(compilation, parentScopes);
        var binder = new ScopeProbeBinder(parent, current);
        var scopes = binder.GetScopes();
        var roots = suppressed
            ? compilation.SymbolLookup.EnumerateGlobalNamespaceRoots().ToArray()
            : [compilation.GlobalNamespace];

        Assert.Same(imported, scopes[0]);
        Assert.Same(current, scopes[1]);
        Assert.Equal(2 + roots.Length, scopes.Count);
        for (var i = 0; i < roots.Length; i++)
            Assert.Same(roots[i], scopes[i + 2]);
        Assert.Same(imported, Assert.Single(parentScopes));

        parentScopes.Add(current);
        var repeated = binder.GetScopes();
        Assert.Equal(scopes.Count, repeated.Count);
        for (var i = 0; i < scopes.Count; i++)
            Assert.Same(scopes[i], repeated[i]);
        Assert.Equal(2, parentScopes.Count);
    }

    private sealed class ScopeSourceBinder(Compilation compilation, IReadOnlyList<NamespaceOrTypeSymbol> scopes) : Binder(null)
    {
        public override Compilation Compilation => compilation;

        protected override IReadOnlyList<NamespaceOrTypeSymbol> GetImportedScopesForTypeResolution() => scopes;
    }

    private sealed class ScopeProbeBinder(Binder parent, NamespaceSymbol currentNamespace) : Binder(parent)
    {
        public override NamespaceSymbol CurrentNamespace => currentNamespace;

        public IReadOnlyList<NamespaceOrTypeSymbol> GetScopes() => GetImportedScopesForTypeResolution();
    }
}
