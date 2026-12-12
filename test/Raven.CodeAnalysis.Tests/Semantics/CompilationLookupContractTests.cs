using System.Collections.Immutable;

using Raven.CodeAnalysis.Metadata;
using Raven.CodeAnalysis.Symbols;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Semantics;

[Trait("Target", "Shared")]
public sealed class CompilationLookupContractTests
{
    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void EarlyTypeLookupCannotHideLaterSourceType(bool metadataHit)
    {
        var services = new Services();
        var lookup = new CompilationSymbolLookup(services);
        var imported = metadataHit ? Type("Item") : null;
        services.Imported = imported;
        Assert.Same(imported, lookup.GetTypeBySimpleName("Item", 0));

        var declared = Type("Item");
        services.SourceGlobalNamespace.AddMember(declared);
        services.SourceDeclarationsDeclared = true;
        Assert.Same(declared, lookup.GetTypeBySimpleName("Item", 0));
        Assert.Same(declared, lookup.GetTypeBySimpleName("Item", 0));
        Assert.Equal(1, services.ImportQueries);
    }

    [Fact]
    public void StableMissesAndHitsAreCachedByNameAndArity()
    {
        var services = new Services { SourceDeclarationsDeclared = true };
        var lookup = new CompilationSymbolLookup(services);
        Assert.Null(lookup.GetTypeBySimpleName("Item", 1));
        Assert.Null(lookup.GetTypeBySimpleName("Item", 1));
        services.Imported = Type("Item");
        Assert.Same(services.Imported, lookup.GetTypeBySimpleName("Item", 0));
        Assert.Same(services.Imported, lookup.GetTypeBySimpleName("Item", 0));
        Assert.Equal(2, services.ImportQueries);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void EarlyNamespaceLookupIncludesNewSourcePartAfterDeclaration(bool metadataHit)
    {
        var services = new Services();
        var lookup = new CompilationSymbolLookup(services);
        var imported = metadataHit ? Child(services.MetadataRoot, "Shared") : null;
        Assert.Same(imported, lookup.GetNamespace("Shared"));

        var declared = Child(services.SourceGlobalNamespace, "Shared");
        services.SourceDeclarationsDeclared = true;
        var resolved = lookup.GetNamespace("Shared");
        if (metadataHit)
            Assert.Equal(new NamespaceSymbol[] { declared, imported! }, Assert.IsType<MergedNamespaceSymbol>(resolved).GetMergedNamespaces());
        else
            Assert.Same(declared, resolved);
        Assert.Same(resolved, lookup.GetNamespace("Shared"));
    }

    [Fact]
    public void NamespacePathsResolveInEachAssemblyAndSkipEmptySegments()
    {
        var services = new Services { SourceDeclarationsDeclared = true };
        var lookup = new CompilationSymbolLookup(services);
        var child = Child(Child(services.MetadataRoot, "Outer"), "Inner");
        Assert.Same(services.GlobalNamespace, lookup.GetNamespace(null));
        Assert.Same(services.GlobalNamespace, lookup.GetNamespace(""));
        Assert.Same(services.GlobalNamespace, lookup.GetNamespace("..."));
        Assert.Same(child, lookup.GetNamespace(".Outer..Inner."));
        Assert.Null(lookup.GetNamespace("outer.Inner"));
        Assert.Null(lookup.GetNamespace("outer.Inner"));
        Assert.Equal(6, services.Setups);
    }

    [Fact]
    public void SuppressedCompletionUsesIndexedDeclarationsOncePerScope()
    {
        var services = new Services { IsSourceNamespaceLookupDeclarationCompletionSuppressed = true };
        var lookup = new CompilationSymbolLookup(services);
        var child = Child(services.SourceGlobalNamespace, "Scope");
        Assert.Same(child, lookup.LookupNamespaceSourceFirst(null, "Scope"));
        Assert.Null(Assert.Single(services.Declarations));
        services.Declarations.Clear();
        Assert.Null(lookup.LookupNamespaceSourceFirst(child, "Scope", false));
        Assert.Same(child, Assert.Single(services.Declarations));
        services.Indexed = Type("Indexed");
        Assert.Same(services.Indexed, lookup.LookupTypeSourceFirst(child, "Indexed"));
    }

    [Fact]
    public void ScopedLookupPrefersSourceAndRespectsFallback()
    {
        var services = new Services();
        var lookup = new CompilationSymbolLookup(services);
        var scope = Child(services.SourceGlobalNamespace, "Scope");
        var global = Type("Global");
        var local = Type("Local");
        services.SourceGlobalNamespace.AddMember(global);
        scope.AddMember(local);
        Assert.Same(local, lookup.LookupTypeSourceFirst(scope, "Local", false));
        Assert.Null(lookup.LookupTypeSourceFirst(scope, "Global", false));
        Assert.Same(global, lookup.LookupTypeSourceFirst(scope, "Global"));
        Assert.Null(lookup.LookupTypeSourceFirst(null, ""));
    }

    [Fact]
    public void MetadataSiblingUsesCanonicalTypeAndSeparateMetadataOnlyLookup()
    {
        var services = new Services { Canonical = Type("Api"), Imported = Type("Api") };
        var lookup = new CompilationSymbolLookup(services);
        var scope = Child(services.SourceGlobalNamespace, "Shared");
        var other = Make<NamespaceSymbol>(SymbolKind.Namespace, "Shared");
        Set(other, "LookupType", services.Imported);
        services.MetadataRoot.AddMember(other);
        Assert.Same(services.Canonical, lookup.LookupTypeSourceFirst(scope, "Api", false));
        Assert.Same(services.Canonical, lookup.GetTypeByMetadataNameSourceFirst("Shared.Api"));
        Assert.Same(services.Imported, lookup.GetTypeByMetadataNameMetadataOnly("Shared.Api"));
        Assert.Null(lookup.GetTypeByMetadataNameSourceFirst(""));
        Assert.Null(lookup.GetTypeByMetadataNameMetadataOnly(""));
    }

    [Fact]
    public void GlobalLookupKeepsSourceOrderAndDeduplicatesOverlappingRoots()
    {
        var services = new Services();
        var lookup = new CompilationSymbolLookup(services);
        var first = Child(services.SourceGlobalNamespace, "First");
        Child(services.MetadataRoot, "First");
        var second = Child(services.MetadataRoot, "Second");
        Assert.Equal(new NamespaceSymbol[] { services.SourceGlobalNamespace, services.MetadataRoot }, lookup.EnumerateGlobalNamespaceRoots());
        Assert.Equal(new Symbol[] { first, second }, lookup.GetGlobalMembers());
        Assert.Same(first, Assert.Single(lookup.GetGlobalMembers("First")));
        Assert.Same(first, Assert.Single(lookup.GetGlobalMembersSourceFirst("First")));
        Assert.Same(second, Assert.Single(lookup.GetGlobalMembersSourceFirst("Second")));
        Assert.Empty(lookup.GetGlobalMembers(""));
        Assert.Empty(lookup.GetGlobalMembersSourceFirst(""));
    }

    [Fact]
    public void GlobalTypesPreferSourceAcrossRepeatedMetadataDefinitions()
    {
        var services = new Services();
        var lookup = new CompilationSymbolLookup(services);
        var first = Type("First");
        var second = Type("Second");
        services.SourceGlobalNamespace.AddMember(first);
        services.MetadataRoot.AddMember(Type("First"));
        services.MetadataRoot.AddMember(second);
        Assert.Equal(new[] { first, second }, lookup.GetAllGlobalTypes());
    }

    [Fact]
    public void ConversionLookupUsesImportedProviderAndDeduplicatesByIdentity()
    {
        var services = new Services();
        var lookup = new CompilationSymbolLookup(services);
        var first = Type("Conversions");
        Set(services.ReferencedAssemblySymbols.Single(), "GetExtensionConversionContainers",
            ImmutableArray.Create(first, Type("Conversions")));
        Assert.Same(first, Assert.Single(lookup.GetExtensionConversionContainers()));
    }

    private static SourceNamespaceSymbol Child(SourceNamespaceSymbol parent, string name)
        => new(name, parent, parent, [], []);

    private static NamedTypeSymbol Type(string name)
    {
        var type = Named("Reference", "Shared." + name);
        Set(type, "get_Arity", 0);
        Set(type, "get_UnderlyingSymbol", type);
        Set(type, "GetMembers", ImmutableArray<Symbol>.Empty);
        return type;
    }

    private sealed class Services : CompilationLookupServices
    {
        public SourceNamespaceSymbol SourceGlobalNamespace { get; } = new("", Make<Symbol>(SymbolKind.Assembly, "Source"), null, [], []);
        public SourceNamespaceSymbol MetadataRoot { get; } = new("", Make<Symbol>(SymbolKind.Assembly, "Reference"), null, [], []);
        public NamespaceSymbol GlobalNamespace => SourceGlobalNamespace;
        public ImmutableArray<AssemblySymbol> ReferencedAssemblySymbols { get; }
        public bool SourceDeclarationsDeclared { get; set; }
        public bool IsSourceNamespaceLookupDeclarationCompletionSuppressed { get; init; }
        public List<NamespaceSymbol?> Declarations { get; } = [];
        public NamedTypeSymbol? Imported { get; set; }
        public NamedTypeSymbol? Canonical { get; init; }
        public NamedTypeSymbol? Indexed { get; set; }
        public int ImportQueries { get; private set; }
        public int Setups { get; private set; }

        public Services()
        {
            var reference = Make<ImportedAssemblySymbol>(SymbolKind.Assembly, "Reference");
            Set(reference, "get_GlobalNamespace", MetadataRoot);
            Set(reference, "GetTypeBySimpleName", new Func<object?[]?, object?>(_ =>
            {
                ImportQueries++;
                return Imported;
            }));
            ReferencedAssemblySymbols = [reference];
        }

        public void EnsureSetup() => Setups++;
        public void DeclareIndexedSourceNamespace(NamespaceSymbol? parent, string name) => Declarations.Add(parent);
        public NamedTypeSymbol? DeclareIndexedSourceType(NamespaceSymbol? parent, string name) => Indexed;
        public NamedTypeSymbol? GetTypeByMetadataName(string metadataName) => Canonical;
        public NamedTypeSymbol? TryGetMetadataReferenceTypeByMetadataName(string metadataName) => Imported;
    }
}
