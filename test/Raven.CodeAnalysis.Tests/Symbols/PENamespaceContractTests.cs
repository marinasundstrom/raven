using System.Collections.Immutable;
using System.Reflection;

using Raven.CodeAnalysis.Metadata;
using Raven.CodeAnalysis.Symbols;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "DotNet")]
public sealed class PENamespaceContractTests
{
    [Fact]
    public void NamedLookupObservesLateRegistrationsAndCurrentSelectionInOrder()
    {
        var fixture = new Fixture();
        var scope = fixture.Namespace;
        Assert.Empty(scope.GetMembers("Later"));
        var first = MetadataSymbolFixture.Named("First", "Later");
        var second = MetadataSymbolFixture.Named("Second", "Later");

        scope.AddMember(first);
        Assert.Same(first, Assert.Single(scope.GetMembers("Later")));
        scope.AddMember(second);
        Assert.Collection(scope.GetMembers("Later"),
            member => Assert.Same(first, member),
            member => Assert.Same(second, member));

        fixture.Provider.Excluded = first;
        Assert.Same(second, Assert.Single(scope.GetMembers("Later")));
        Assert.True(scope.IsMemberDefined("Later", out var selected));
        Assert.Same(second, selected);
        Assert.Equal(1, fixture.NamedReads);
        Assert.Equal(0, fixture.AllReads);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void RepeatedMissesObserveFallbackSelectionAndLaterDeclarations(bool loadAll)
    {
        var fixture = new Fixture();
        var scope = fixture.Namespace;
        if (loadAll)
            _ = scope.GetMembers();

        fixture.Provider.Excluded = fixture.Type;
        Assert.Null(scope.LookupType("Later"));
        Assert.Equal("Example.Later", fixture.FallbackName);
        Assert.Null(scope.LookupType("Other"));
        Assert.Equal("Example.Other", fixture.FallbackName);
        fixture.Provider.Excluded = null;
        Assert.Same(fixture.Type, scope.LookupType("Later"));
        Assert.Equal("Example.Later", fixture.FallbackName);

        var declared = MetadataSymbolFixture.Named("Local", "Later");
        scope.AddMember(declared);
        Assert.Same(declared, scope.LookupType("Later"));
        Assert.Equal(loadAll ? 0 : 2, fixture.NamedReads);
    }

    [Fact]
    public void NamedIndexKeepsLateNamespacesTypesAndCaseVariantsSeparate()
    {
        var fixture = new Fixture();
        var scope = fixture.Namespace;
        var type = MetadataSymbolFixture.Named("Types", "Inner");
        var lower = MetadataSymbolFixture.Named("Types", "inner");
        scope.AddMember(type);
        Assert.Same(type, scope.LookupType("Inner"));
        Assert.Null(scope.LookupNamespace("Inner"));

        var child = new PENamespaceSymbol(fixture.Provider, "Inner", scope, scope);
        scope.AddMember(lower);
        Assert.Same(child, scope.LookupNamespace("Inner"));
        Assert.Same(type, scope.LookupType("Inner"));
        Assert.Same(lower, scope.LookupType("inner"));
        Assert.Collection(scope.GetMembers("Inner"),
            first => Assert.Same(type, first),
            second => Assert.Same(child, second));

        fixture.Provider.Excluded = type;
        Assert.True(scope.IsMemberDefined("Inner", out var selected));
        Assert.Same(child, selected);
        Assert.Same(child, Assert.Single(scope.GetMembers("Inner")));
        Assert.Equal(0, fixture.AllReads);
    }

    [Fact]
    public void SingletonLookupChecksCaseAndTransitionsToMultipleNames()
    {
        var fixture = new Fixture();
        var scope = fixture.Namespace;
        var widget = Assert.Single(scope.GetMembers("Widget"));
        Assert.Empty(scope.GetMembers("widget"));
        Assert.False(scope.IsMemberDefined("Other", out _));
        Assert.Null(scope.LookupNamespace("Widget"));

        var other = MetadataSymbolFixture.Named("Types", "Other");
        scope.AddMember(other);
        Assert.Same(other, scope.LookupType("Other"));
        Assert.Same(widget, Assert.Single(scope.GetMembers("Widget")));
        Assert.Empty(scope.GetMembers("widget"));
        Assert.Equal(0, fixture.AllReads);
    }

    [Fact]
    public void NamedLookupLoadsOnceWithoutEnumeratingWholeNamespace()
    {
        var fixture = new Fixture();
        Assert.Same(fixture.Type, fixture.Namespace.LookupType("Widget"));
        Assert.Same(fixture.Type, fixture.Namespace.LookupType("Widget"));
        Assert.True(fixture.Namespace.IsMemberDefined("Widget", out var member));
        Assert.Same(fixture.Type, member);
        Assert.Equal(1, fixture.NamedReads);
        Assert.Equal(0, fixture.AllReads);
    }

    [Fact]
    public void FullLookupRetainsModuleInterningAndAvoidsLaterLoads()
    {
        var fixture = new Fixture();
        Assert.Single(fixture.Namespace.GetMembers("Widget"));
        Assert.Single(fixture.Namespace.GetMembers());
        Assert.Single(fixture.Namespace.GetMembers());
        Assert.Single(fixture.Namespace.GetMembers("Widget"));
        Assert.Equal(1, fixture.NamedReads);
        Assert.Equal(1, fixture.AllReads);
        Assert.Equal(1, fixture.Registrations);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void FailedLoadCanBeRetried(bool all)
    {
        var fixture = new Fixture { FailNextRead = true };
        Assert.Throws<InvalidOperationException>(() => { if (all) fixture.Namespace.GetMembers(); else fixture.Namespace.GetMembers("Widget"); });
        Assert.False(fixture.Namespace.IsLoadingMembers);
        Assert.Single(all ? fixture.Namespace.GetMembers() : fixture.Namespace.GetMembers("Widget"));
        Assert.Equal(2, all ? fixture.AllReads : fixture.NamedReads);
    }

    [Fact]
    public void ChildNamespaceUsesQualifiedName()
    {
        var fixture = new Fixture { HasChild = true };
        Assert.Equal("Inner", fixture.Namespace.LookupNamespace("Inner")!.Name);
        Assert.Equal("Example.Inner", fixture.CreatedNamespace);
    }

    [Fact]
    public void ProviderSelectionFiltersMembersAndFallback()
    {
        var fixture = new Fixture();
        fixture.Provider.Excluded = fixture.Type;
        Assert.Empty(fixture.Namespace.GetMembers("Widget"));
        Assert.Null(fixture.Namespace.LookupType("Widget"));
        Assert.False(fixture.Namespace.IsMemberDefined("Widget", out _));
        Assert.Equal("Example.Widget", fixture.FallbackName);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void ModuleDeclarationPolicyAndNamespaceIdentityAreIndependent(bool modules)
    {
        var fixture = new Fixture();
        fixture.Provider.UsesModuleDeclarations = modules;
        Assert.Equal(modules, fixture.Namespace.IsModule);
        Assert.True(fixture.Namespace.IsNamespace);
        Assert.Equal("Example", fixture.Namespace.MetadataName);
        Assert.Equal("N:Example", fixture.Namespace.DocumentationMemberId);
        Assert.Equal(string.Empty, fixture.Root.MetadataName);
        Assert.Equal("<global>", fixture.Root.ToString());
        Assert.Same(fixture.Module, fixture.Namespace.ContainingModule);
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void NestedNamespaceIdentityDoesNotLoadMembers(bool explicitModule)
    {
        var fixture = new Fixture();
        var nested = explicitModule
            ? new PENamespaceSymbol(fixture.Provider, fixture.Module, "Inner", fixture.Namespace, fixture.Namespace)
            : new PENamespaceSymbol(fixture.Provider, "Inner", fixture.Namespace, fixture.Namespace);

        Assert.Equal("Example.Inner", nested.ToMetadataName());
        Assert.Equal("Example.Inner", nested.MetadataName);
        Assert.Equal("Example.Inner", nested.ToString());
        Assert.Equal("N:Example.Inner", nested.DocumentationMemberId);
        Assert.Equal(string.Empty, fixture.Root.ToMetadataName());
        Assert.Same(fixture.Module, nested.ContainingModule);
        Assert.Equal(0, fixture.NamedReads);
        Assert.Equal(0, fixture.AllReads);
    }

    [Fact]
    public void ExtensionLookupUsesModuleIndex()
    {
        var fixture = new Fixture();
        Assert.Empty(fixture.Namespace.GetExtensionMethodContainers(" "));
        Assert.Same(fixture.Type, Assert.Single(fixture.Namespace.GetExtensionMethodContainers("Run")));
        Assert.Equal("Example:Run", fixture.ExtensionQuery);
        Assert.Equal(0, fixture.AllReads);
        Assert.Equal(0, fixture.NamedReads);
    }

    [Fact]
    public void FailedAssemblyCompletionRetriesWithoutDuplicatingInternedTypes()
    {
        var fixture = new Fixture();
        var assembly = MetadataSymbolFixture.Make<ReflectionAssemblySymbol>(SymbolKind.Assembly, "Nested");
        var completions = 0;
        MetadataSymbolFixture.Set(assembly, "Complete", (Func<object?[]?, object?>)(_ =>
        {
            if (++completions == 1) throw new InvalidOperationException("Completion unavailable");
            return null;
        }));
        fixture.Namespace.AddMember(assembly);
        Assert.Throws<InvalidOperationException>(() => fixture.Namespace.GetMembers());
        Assert.Equal(2, fixture.Namespace.GetMembers().Length);
        Assert.Equal(2, completions);
        Assert.Equal(1, fixture.Registrations);
        Assert.Equal(2, fixture.AllReads);
    }

    [Fact]
    public void GeneratedVisitorDispatchesToNamespace()
    {
        var fixture = new Fixture();
        Assert.Same(fixture.Namespace, fixture.Namespace.Accept(new Visitor()));
    }

    private sealed class Visitor : SymbolVisitor<NamespaceSymbol>
    {
        public override NamespaceSymbol VisitNamespace(NamespaceSymbol symbol) => symbol;
    }

    private sealed class Provider : ReflectionNamespaceTypeProvider
    {
        public bool UsesModuleDeclarations { get; set; }
        public Symbol? Excluded { get; set; }
        public bool IsSelectedDeclaration(Symbol symbol) => !ReferenceEquals(symbol, Excluded);
    }

    private sealed class Fixture
    {
        public Provider Provider { get; } = new();
        public ReflectionNamespaceModule Module { get; }
        public PENamespaceSymbol Root { get; }
        public PENamespaceSymbol Namespace { get; }
        public NamedTypeSymbol Type { get; } = MetadataSymbolFixture.Named("Fixture", "Widget");
        public int NamedReads { get; private set; }
        public int AllReads { get; private set; }
        public int Registrations { get; private set; }
        public bool FailNextRead { get; set; }
        public bool HasChild { get; set; }
        public string? CreatedNamespace { get; private set; }
        public string? FallbackName { get; private set; }
        public string? ExtensionQuery { get; private set; }

        public Fixture()
        {
            Module = MetadataSymbolFixture.Make<ReflectionNamespaceModule>(SymbolKind.Module, "Fixture");
            var assembly = MetadataSymbolFixture.Make<ReflectionAssemblySymbol>(SymbolKind.Assembly, "Fixture");
            MetadataSymbolFixture.Set(Module, "get_ContainingAssembly", assembly);
            Root = new PENamespaceSymbol(Provider, Module, string.Empty, Module, null);
            Namespace = new PENamespaceSymbol(Provider, Module, "Example", Root, Root);
            MetadataSymbolFixture.Set(Module, "GetTopLevelTypesInNamespace", (Func<object?[]?, object?>)(args =>
            {
                if (args!.Length == 1) AllReads++; else NamedReads++;
                if (FailNextRead) { FailNextRead = false; throw new InvalidOperationException("Transient metadata failure"); }
                return args.Length == 1 || (string)args[1]! == "Widget" ? ImmutableArray.Create(typeof(string)) : ImmutableArray<System.Type>.Empty;
            }));
            MetadataSymbolFixture.Set(Module, "GetType", (Func<object?[]?, object?>)(_ =>
            {
                if (Registrations == 0) { Namespace.AddMember(Type); Registrations++; }
                return Type;
            }));
            MetadataSymbolFixture.Set(Module, "GetDirectNestedNamespaceNames", ImmutableArray<string>.Empty);
            MetadataSymbolFixture.Set(Module, "MetadataNamespaceExists", (Func<object?[]?, object?>)(args => HasChild && (string)args![0]! == "Example.Inner"));
            MetadataSymbolFixture.Set(Module, "GetOrCreateNamespaceSymbol", (Func<object?[]?, object?>)(args =>
            {
                CreatedNamespace = (string)args![0]!;
                var child = MetadataSymbolFixture.Make<NamespaceSymbol>(SymbolKind.Namespace, "Inner");
                Namespace.AddMember(child);
                return child;
            }));
            MetadataSymbolFixture.Set(Module, "GetExtensionMethodContainersInNamespace", (Func<object?[]?, object?>)(args =>
            {
                ExtensionQuery = args![0] + ":" + args[1];
                return ImmutableArray.Create(typeof(string));
            }));
            MetadataSymbolFixture.Set(assembly, "GetTypeByMetadataName", (Func<object?[]?, object?>)(args => { FallbackName = (string)args![0]!; return Type; }));
        }
    }
}
