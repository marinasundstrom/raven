using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Tests;
using Raven.CodeAnalysis.Tests.Symbols;

namespace Raven.CodeAnalysis.Semantics.Binding;

[Trait("Target", "Shared")]
public sealed class BinderScopeContractTests
{
    [Fact]
    public void ChildScopesInheritTheRootCompilationBeforeASemanticModelExists()
    {
        var compilation = Compilation.Create("Root", [], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var root = compilation.GlobalBinder;
        var child = new NamespaceBinder(root, root.DeclaredNamespace);
        var nested = new ScopeProbeBinder(child, root.DeclaredNamespace);

        Assert.Same(root, compilation.GlobalBinder);
        Assert.Same(compilation, nested.Compilation);
        Assert.Same(compilation.GlobalNamespace, compilation.GetNamespaceSymbol(null));
        Assert.Null(nested.SemanticModel);
        Assert.Throws<InvalidOperationException>(() => nested.RequiredSemanticModel);
    }

    [Fact]
    public void ChildScopesInheritTheCompilationUnitSemanticModel()
    {
        var tree = SyntaxTree.ParseText("class C {}");
        var compilation = Compilation.Create("Model", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var model = compilation.GetSemanticModel(tree);
        var owner = new CompilationUnitBinder(compilation.GlobalBinder, model);
        var child = new ScopeProbeBinder(owner, compilation.GlobalNamespace);

        Assert.Same(model, child.SemanticModel);
        Assert.Same(model, child.RequiredSemanticModel);
    }

    [Fact]
    public void RootWithoutCompilationRejectsCompilationAccess()
    {
        Assert.Throws<InvalidOperationException>(() => new DetachedBinder().Compilation);
    }

    private sealed class DetachedBinder() : Binder(null);

    [Fact]
    public void ExtensionConstraintSubstitutionRewritesNestedArrayElements()
    {
        var compilation = Compilation.Create("Constraints", [], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        ExtensionConstraintServices services = new RootBinder(compilation);
        var parameter = MetadataSymbolFixture.Parameter("T", 0);
        var argument = compilation.GetSpecialType(SpecialType.System_Int32);
        var array = Assert.IsAssignableFrom<ArrayTypeSymbol>(compilation.CreateArrayTypeSymbol(parameter));
        var constraint = compilation.GetTypeByMetadataName("System.Collections.Generic.IEnumerable`1")!.Construct(array);
        var result = Assert.IsAssignableFrom<NamedTypeSymbol>(services.SubstituteConstraint(constraint,
            new Dictionary<TypeParameterSymbol, TypeSymbol> { [parameter] = argument }));

        Assert.Same(argument, Assert.IsAssignableFrom<ArrayTypeSymbol>(Assert.Single(result.TypeArguments)).ElementType);
        Assert.Same(parameter, array.ElementType);
    }

    [Fact]
    public void ImportLookupOrdersScopeThenTypeThenParentAndDropsRepeatedMembers()
    {
        var tree = SyntaxTree.ParseText("""
            namespace Inner

            class Widget {}

            extension OuterExtensions for Widget {
                func ReadOuter() -> int => 1
            }

            extension TypeExtensions for Widget {
                func ReadType() -> int => 2
            }

            extension LocalExtensions for Widget {
                func ReadLocal() -> int => 3
            }
            """);
        var compilation = Compilation.Create("OrderedExtensions", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        _ = compilation.GetDiagnostics();
        var receiver = compilation.GetTypeByMetadataName("Inner.Widget")!;
        var root = new RootBinder(compilation);
        var scope = new NamespaceBinder(root, receiver.ContainingNamespace!);
        var local = Assert.Single(scope.LookupExtensionMethods("ReadLocal", receiver)).ContainingType!;
        var direct = Assert.Single(scope.LookupExtensionMethods("ReadType", receiver)).ContainingType!;
        var binder = new ImportBinder(scope, [local], [direct, local], new Dictionary<string, IReadOnlyList<AliasSymbol>>());

        string[] expected = ["ReadLocal", "ReadType", "ReadOuter"];
        Assert.Equal(expected, binder.LookupExtensionMethods("Read", receiver, true).Select(method => method.Name));
        Assert.True(binder.TryGetCachedExtensionMethods("Read", receiver, true, out var cached));
        Assert.Equal(expected, cached.Select(method => method.Name));
        Assert.Single(binder.LookupExtensionMethodsByName("ReadLocal"));
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void ParentCacheDoesNotStandInForUnsearchedScope(bool import)
    {
        var tree = SyntaxTree.ParseText("""
            namespace Inner

            class Widget {}

            extension WidgetExtensions for Widget {
                func Read() -> int => 1
            }
            """);
        var compilation = Compilation.Create("ScopeExtensions", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        _ = compilation.GetDiagnostics();
        var receiver = compilation.GetTypeByMetadataName("Inner.Widget")!;
        var scope = receiver.ContainingNamespace!;
        var parent = new ImportBinder(new RootBinder(compilation), [], [], new Dictionary<string, IReadOnlyList<AliasSymbol>>());
        Binder child = import
            ? new ImportBinder(parent, [scope], [], new Dictionary<string, IReadOnlyList<AliasSymbol>>())
            : new NamespaceBinder(parent, scope);

        Assert.Empty(parent.LookupExtensionMethods("Read", receiver));
        Assert.True(parent.TryGetCachedExtensionMethods("Read", receiver, false, out _));
        Assert.False(child.TryGetCachedExtensionMethods("Read", receiver, false, out _));
        var method = Assert.Single(child.LookupExtensionMethods("Read", receiver));
        Assert.True(child.TryGetCachedExtensionMethods("Read", receiver, false, out var cached));
        Assert.Same(method, Assert.Single(cached));
    }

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

    [Theory]
    [InlineData("System.String", 0)]
    [InlineData("System.Collections.Generic.List", 1)]
    public void QualifiedMetadataFallbackUsesExactArity(string name, int arity)
    {
        var compilation = Compilation.Create("Fallback", [], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var expected = compilation.GetTypeByMetadataName(arity == 0 ? name : $"{name}`{arity}");
        Assert.NotNull(expected);
        Assert.Same(expected, new RootBinder(compilation).Lookup(name.Split('.'), arity));
    }

    private sealed class RootBinder(Compilation compilation) : Binder(null)
    {
        public override Compilation Compilation => compilation;

        internal NamedTypeSymbol? Lookup(string[] parts, int arity)
            => LookupNamedTypeByParts(parts, [], arity).Definition;
    }

    private sealed class ScopeProbeBinder(Binder parent, NamespaceSymbol currentNamespace) : Binder(parent)
    {
        public override NamespaceSymbol DeclaredNamespace => currentNamespace;

        public IReadOnlyList<NamespaceOrTypeSymbol> GetScopes() => GetImportedScopesForTypeResolution();
    }
}
