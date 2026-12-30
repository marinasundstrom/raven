using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "Shared")]
public sealed class SourceContainerContractTests
{
    [Fact]
    public void SystemNamespaceRegistersOnceAndRetainsDeclarationOrder()
    {
        var assembly = new SourceAssemblySymbol(new Services(), "Test", []);
        var module = new SourceModuleSymbol("Main", assembly, [], [], []);
        var global = (SourceNamespaceSymbol)module.GlobalNamespace;
        var first = SyntaxTree.ParseText("namespace System { }", path: "a.rvn");
        var second = SyntaxTree.ParseText("namespace System { }", path: "b.rvn");
        var system = Compilation.CreateSystemNamespace(module, global,
            [(BaseNamespaceDeclarationSyntax)first.GetRoot().Members.Single(), (BaseNamespaceDeclarationSyntax)second.GetRoot().Members.Single()]);

        Assert.Same(system, Assert.Single(global.GetMembers("System")));
        Assert.Same(module, system.ContainingModule);
        Assert.Equal(new[] { first, second }, system.Locations.Select(location => location.SourceTree));
        Assert.Equal(new[] { first, second }, system.DeclaringSyntaxReferences.Select(reference => reference.SyntaxTree));
    }

    [Fact]
    public void AssemblyAndModuleGlobalNamespacesAreStableUnderConcurrentAccess()
    {
        var assembly = new SourceAssemblySymbol(new Services(), "Test", []);
        var module = new SourceModuleSymbol("Main", assembly, [], [], []);
        var globals = new NamespaceSymbol[32];
        Parallel.For(0, globals.Length, i => globals[i] = assembly.GlobalNamespace);
        Assert.All(globals, item => Assert.Same(module.GlobalNamespace, item));
        Assert.Same(module, Assert.Single(assembly.Modules));
        Assert.Equal("Test", assembly.FullName);
        Assert.Same(assembly, module.ContainingAssembly);
        Assert.Same(module, module.GlobalNamespace.ContainingModule);
        Assert.Same(assembly, module.GlobalNamespace.ContainingAssembly);
    }

    [Fact]
    public void MultipleModulesMergeGlobalNamespaces()
    {
        var assembly = new SourceAssemblySymbol(new Services(), "Test", []);
        var first = new SourceModuleSymbol("First", assembly, [], [], []);
        var second = new SourceModuleSymbol("Second", assembly, [], [], []);
        Assert.IsType<MergedNamespaceSymbol>(assembly.GlobalNamespace);
        Assert.Equal(new[] { first.GlobalNamespace, second.GlobalNamespace }, ((MergedNamespaceSymbol)assembly.GlobalNamespace).GetMergedNamespaces());
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void NamespacePolicyAndDeclarationCompletionRemainOwnedByServices(bool modules)
    {
        var services = new Services { NamespacesRepresentModules = modules };
        var assembly = new SourceAssemblySymbol(services, "Test", []);
        var module = new SourceModuleSymbol("Main", assembly, [], [], []);
        var global = module.GlobalNamespace;
        var child = new SourceNamespaceSymbol("Demo", global, global, [], []);
        Assert.Equal(modules, child.IsModule);
        Assert.Equal("Demo", child.MetadataName);
        Assert.Equal("Demo", child.ToString());
        Assert.Same(child, global.LookupNamespace("Demo"));
        Assert.Empty(services.CompletionRequests);
        Assert.Null(child.LookupType("Missing"));
        Assert.Equal(new[] { true }, services.CompletionRequests);
        Assert.Same(child, module.GetModuleNamespace(child));
        Assert.Equal(new[] { true, false }, services.CompletionRequests);
        Assert.True(global.IsMemberDefined("Demo", out var member));
        Assert.Same(child, member);
    }

    [Fact]
    public void NamespaceIdentityIsAvailableDuringParentRegistration()
    {
        var assembly = new SourceAssemblySymbol(new Services(), "Test", []);
        var module = new SourceModuleSymbol("Main", assembly, [], [], []);
        var parent = Make<RegistrationNamespace>(SymbolKind.Namespace, "Parent");
        Set(parent, "get_IsGlobalNamespace", false);
        Set(parent, "get_ContainingNamespace", module.GlobalNamespace);
        string? registeredName = null;
        Set(parent, "AddMember", (Func<object?[]?, object?>)(arguments =>
        {
            registeredName = ((NamespaceSymbol)arguments![0]!).MetadataName;
            return null;
        }));

        var child = new SourceNamespaceSymbol("Inner", parent, parent, [], []);

        Assert.Equal("Parent.Inner", registeredName);
        Assert.Equal(registeredName, child.MetadataName);
    }

    internal interface RegistrationNamespace : NamespaceSymbol, SymbolMemberContainer { }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void NestedNamespaceIdentityDoesNotCompleteDeclarations(bool explicitModule)
    {
        var services = new Services();
        var assembly = new SourceAssemblySymbol(services, "Test", []);
        var module = new SourceModuleSymbol("Main", assembly, [], [], []);
        var global = module.GlobalNamespace;
        var parent = new SourceNamespaceSymbol("Demo", global, global, [], []);
        var child = explicitModule
            ? new SourceNamespaceSymbol(module, "Inner", parent, null, parent, [], [])
            : new SourceNamespaceSymbol("Inner", parent, parent, [], []);

        Assert.Equal("Demo.Inner", child.ToMetadataName());
        Assert.Equal("Demo.Inner", child.MetadataName);
        Assert.Equal("Demo.Inner", child.ToString());
        Assert.Equal(string.Empty, global.ToMetadataName());
        Assert.Same(module, child.ContainingModule);
        Assert.Empty(services.CompletionRequests);
    }

    [Fact]
    public void MetadataLookupHandlesGenericNestedTypesAndNamespaceCollisions()
    {
        var assembly = new SourceAssemblySymbol(new Services(), "Test", []);
        var module = new SourceModuleSymbol("Main", assembly, [], [], []);
        var global = module.GlobalNamespace;
        var ns = new SourceNamespaceSymbol("Demo", global, global, [], []);
        var inner = Type("Inner", 1);
        var outer = Type("Outer", 1, [inner]);
        ((SymbolMemberContainer)ns).AddMember(outer);
        _ = new SourceNamespaceSymbol("Outer`1", ns, ns, [], []);
        Assert.Same(outer, assembly.GetTypeByMetadataName("Demo.Outer`1"));
        Assert.Same(inner, assembly.GetTypeByMetadataName("Demo.Outer`1+Inner`1"));
        Assert.Same(inner, assembly.GetTypeByMetadataName("Demo.Outer`1.Inner`1"));
        Assert.Null(assembly.GetTypeByMetadataName("Demo.Outer`2"));
        Assert.Null(assembly.GetTypeByMetadataName(" "));
        Assert.Null(assembly.GetTypeByMetadataName("Demo.Outer`1+Missing"));
    }

    [Fact]
    public void MetadataMemberLookupUsesLocalDeclarationsBeforeReferencedAssemblies()
    {
        var services = new Services();
        var reference = Make<AssemblySymbol>(SymbolKind.Assembly, "Reference");
        var imported = Type("Imported", 0);
        services.ReferencedTypes[reference] = imported;
        var assembly = new SourceAssemblySymbol(services, "Test", []);
        var module = new SourceModuleSymbol("Main", assembly, [reference], [], []);
        Assert.Same(reference, Assert.Single(module.ReferencedAssemblySymbols));
        Assert.Same(imported, module.ResolveMetadataMember(module.GlobalNamespace, "Imported"));
        Assert.Equal(1, services.ReferenceLookupCount);
        var local = Type("Imported", 0);
        ((SymbolMemberContainer)module.GlobalNamespace).AddMember(local);
        Assert.Same(local, module.ResolveMetadataMember(module.GlobalNamespace, "Imported"));
        Assert.Null(module.ResolveMetadataMember(module.GlobalNamespace, "Missing"));
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void TypeLookupIgnoresNonNamedMembersAndSeesLaterRegistrations(bool merged)
    {
        var assembly = new SourceAssemblySymbol(new Services(), "Test", []);
        var module = new SourceModuleSymbol("Main", assembly, [], [], []);
        var source = (SourceNamespaceSymbol)module.GlobalNamespace;
        NamespaceSymbol lookup = merged ? new MergedNamespaceSymbol([source], null) : source;
        source.AddMember(Make<TypeParameterSymbol>(SymbolKind.TypeParameter, "Item"));
        source.AddMember(Make<Symbol>(SymbolKind.Method, "Item"));

        Assert.Null(lookup.LookupType("Item"));
        Assert.Null(source.LookupTypeDeclared("Item"));

        var item = Type("Item", 0);
        source.AddMember(item);
        Assert.Same(item, lookup.LookupType("Item"));
        Assert.Same(item, source.LookupTypeDeclared("Item"));

        source.AddMember(item);
        Assert.Same(item, lookup.LookupType("Item"));
        Assert.Same(item, source.LookupTypeDeclared("Item"));
        Assert.Null(lookup.LookupType("Missing"));
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void TypeLookupReevaluatesAritySelectionAfterRegistration(bool merged)
    {
        var services = new Services();
        var assembly = new SourceAssemblySymbol(services, "Test", []);
        var module = new SourceModuleSymbol("Main", assembly, [], [], []);
        var source = (SourceNamespaceSymbol)module.GlobalNamespace;
        NamespaceSymbol lookup = merged ? new MergedNamespaceSymbol([source], null) : source;
        var one = Type("Item", 1);
        var two = Type("Item", 2);
        var zero = Type("Item", 0);

        source.AddMember(one);
        Assert.Same(one, source.LookupTypeDeclared("Item"));
        Assert.Empty(services.CompletionRequests);
        Assert.Same(one, lookup.LookupType("Item"));

        source.AddMember(two);
        Assert.Null(lookup.LookupType("Item"));
        Assert.Null(source.LookupTypeDeclared("Item"));

        source.AddMember(zero);
        Assert.Same(zero, lookup.LookupType("Item"));
        Assert.Same(zero, source.LookupTypeDeclared("Item"));
    }

    [Fact]
    public void NamedMemberQueriesPreserveSnapshotsOrderAndLaterRegistrations()
    {
        var services = new Services();
        var assembly = new SourceAssemblySymbol(services, "Test", []);
        var module = new SourceModuleSymbol("Main", assembly, [], [], []);
        var source = (SourceNamespaceSymbol)module.GlobalNamespace;
        var missing = source.GetMembers("Item");
        Assert.False(missing.IsDefault);
        Assert.Empty(missing);

        var first = Type("Item", 0);
        var differentlyCased = Type("item", 0);
        var second = Make<Symbol>(SymbolKind.Method, "Item");
        source.AddMember(first);
        source.AddMember(differentlyCased);
        var before = source.GetMembers("Item");
        Assert.Same(first, Assert.Single(before));
        Assert.Same(differentlyCased, Assert.Single(source.GetMembers("item")));

        source.AddMember(second);
        source.AddMember(first);
        var after = source.GetMembers("Item");
        Assert.Collection(after,
            item => Assert.Same(first, item),
            item => Assert.Same(second, item),
            item => Assert.Same(first, item));
        Assert.Empty(missing);
        Assert.Same(first, Assert.Single(before));
        Assert.Empty(source.GetMembers("ITEM"));
        Assert.Empty(services.CompletionRequests);
    }

    private static NamedTypeSymbol Type(string name, int arity, ImmutableArray<Symbol> members = default)
    {
        var type = Make<NamedTypeSymbol>(SymbolKind.Type, name);
        Set(type, "get_MetadataName", arity == 0 ? name : name + "`" + arity);
        Set(type, "get_TypeArguments", ImmutableArray<TypeSymbol>.Empty);
        Set(type, "get_TypeParameters", ImmutableArray<TypeParameterSymbol>.Empty);
        Set(type, "get_Arity", arity);
        Set(type, "GetMembers", (Func<object?[]?, object?>)(args => members.IsDefault ? ImmutableArray<Symbol>.Empty
            : args is { Length: > 0 } ? members.Where(item => item.Name == (string)args[0]!).ToImmutableArray() : members));
        return type;
    }
    private sealed class Services : SourceContainerServices
    {
        public string RecordCloneMethodName => "<Clone>$";
        public bool NamespacesRepresentModules { get; init; }
        public bool IsReleaseOptimizationEnabled => true;
        public OperatorTypeProvider OperatorTypes => throw new NotSupportedException();
        public List<bool> CompletionRequests { get; } = [];
        public void EnsureSourceDeclarations(bool respectNamespaceLookupSuppression) => CompletionRequests.Add(respectNamespaceLookupSuppression);
        public Dictionary<AssemblySymbol, NamedTypeSymbol> ReferencedTypes { get; } = new(System.Collections.Generic.ReferenceEqualityComparer.Instance);
        public int ReferenceLookupCount { get; private set; }
        public NamedTypeSymbol? FindReferencedType(AssemblySymbol assembly, string metadataName)
        {
            ReferenceLookupCount++;
            return ReferencedTypes.TryGetValue(assembly, out var type) && type.MetadataName == metadataName ? type : null;
        }
        public TypeSymbol? LastOwner { get; private set; }
        public ImmutableArray<Symbol> GetFunctionContractMembers(TypeSymbol owner)
        {
            LastOwner = owner;
            return [];
        }
        public SyntaxTree[] SyntaxTrees => [];
        public bool UsesDeferredSourceAttributes => false;
        public bool SourceDeclarationsComplete => true;
        public SourceAttributeDeclarationContext GetAttributeDeclarationContext(Symbol owner) => default;
        public bool TryGetCurrentDeclaringSyntax(SyntaxReference reference, out SyntaxNode syntax)
        {
            syntax = reference.GetSyntax();
            return true;
        }
        public SourceAttributeBinding? BindAttribute(Symbol owner, AttributeSyntax syntax) => null;
        public void PublishAttributeDiagnostics(SourceAttributeBinding attribute) => throw new NotSupportedException();
        public NamedTypeSymbol? GetTypeByMetadataName(string metadataName) => null;
        public bool IsPrimaryConstructor(Symbol symbol) => false;
        public bool IsNamespaceContainer(Symbol symbol) => false;
        public NamedTypeSymbol GetSpecialType(SpecialType specialType) => throw new NotSupportedException();
        public Conversion ClassifyConversion(TypeSymbol source, TypeSymbol destination, bool includeUserDefined) => throw new NotSupportedException();
        public ImmutableArray<AttributeData> GetAttributesForUsageValidation(Symbol symbol) => [];
    }

}
