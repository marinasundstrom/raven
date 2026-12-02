using Raven.CodeAnalysis.Tests;
using Raven.CodeAnalysis.Tests.Symbols;

namespace Raven.CodeAnalysis.Semantics.Binding;

[Trait("Target", "Shared")]
public sealed class BinderScopeContractTests
{
    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void NestedImportsPreserveOrderIdentityAndInputOwnership(bool initiallySuppressed)
    {
        var compilation = Compilation.Create("ScopeContracts", [], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        _ = compilation.GetSpecialType(SpecialType.System_String);
        var imported = MetadataSymbolFixture.Make<NamespaceSymbol>(SymbolKind.Namespace, "SameName");
        var outer = MetadataSymbolFixture.Make<NamespaceSymbol>(SymbolKind.Namespace, "SameName");
        var inner = MetadataSymbolFixture.Make<NamespaceSymbol>(SymbolKind.Namespace, "Inner");
        var nearest = MetadataSymbolFixture.Make<NamespaceSymbol>(SymbolKind.Namespace, "Nearest");
        var outerImports = new List<NamespaceOrTypeSymbol> { imported, outer };
        var innerImports = new List<NamespaceOrTypeSymbol> { nearest, imported };
        var root = new RootBinder(compilation);
        var outerBinder = new ScopeProbeBinder(root, outer);
        var firstImport = new ImportBinder(outerBinder, outerImports, [], new Dictionary<string, IReadOnlyList<AliasSymbol>>());
        var innerBinder = new ScopeProbeBinder(firstImport, inner);
        var secondImport = new ImportBinder(innerBinder, innerImports, [], new Dictionary<string, IReadOnlyList<AliasSymbol>>());
        var binder = new ScopeProbeBinder(secondImport, inner);

        foreach (var suppressed in new[] { initiallySuppressed, !initiallySuppressed, initiallySuppressed })
        {
            using var suppression = suppressed ? compilation.SuppressSourceNamespaceLookupDeclarationCompletion() : null;
            var roots = suppressed
                ? compilation.SymbolLookup.EnumerateGlobalNamespaceRoots().ToArray()
                : [compilation.GlobalNamespace];
            NamespaceOrTypeSymbol[] expected = [nearest, imported, outer, .. roots, inner];
            var actual = binder.GetScopes();
            Assert.Equal(expected.Length, actual.Count);
            for (var i = 0; i < expected.Length; i++)
                Assert.Same(expected[i], actual[i]);
        }

        Assert.Equal(2, outerImports.Count);
        Assert.Equal(2, innerImports.Count);
        var before = binder.GetScopes();
        var added = MetadataSymbolFixture.Make<NamespaceSymbol>(SymbolKind.Namespace, "Added");
        innerImports.Add(added);
        var after = binder.GetScopes();
        Assert.Equal(before.Count + 1, after.Count);
        Assert.Same(added, after[2]);
        Assert.DoesNotContain(before, scope => ReferenceEquals(scope, added));
    }

    private sealed class RootBinder(Compilation compilation) : Binder(null)
    {
        public override Compilation Compilation => compilation;
    }

    private sealed class ScopeProbeBinder(Binder parent, NamespaceSymbol currentNamespace) : Binder(parent)
    {
        public override NamespaceSymbol CurrentNamespace => currentNamespace;

        public IReadOnlyList<NamespaceOrTypeSymbol> GetScopes() => GetImportedScopesForTypeResolution();
    }
}
