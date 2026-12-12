using System.Collections.Immutable;

using Raven.CodeAnalysis.Metadata;
using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "Shared")]
public sealed class SynthesizedTypeContractTests
{
    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void NamespaceContainerTracksDistinctTreesAndSpans(bool nativeIdentity)
    {
        var services = new Services();
        var compilation = Compilation.Create("Owner");
        var owner = services.Namespace;
        var first = SyntaxTree.ParseText("class A {} class B {}").GetRoot();
        var second = SyntaxTree.ParseText("class A {}").GetRoot();
        var container = Register(first.Members[0]);
        Assert.Same(container, Register(first.Members[0]));
        Assert.Same(container, Register(first.Members[1]));
        Assert.Same(container, Register(second.Members[0]));
        Assert.Equal(3, container.DeclaringSyntaxReferences.Length);
        Assert.Equal(3, container.Locations.Length);
        Assert.Equal(nativeIdentity, container.UsesNativeMemberIdentity);
        Assert.Same(container, compilation.GetNamespaceMembersContainer(new MergedNamespaceSymbol([owner], null)));
        Assert.True(compilation.IsNamespaceMemberContainer(container));
        var field = new SourceFieldSymbol("Value", services.Int, true, false, true, 42,
            container, container, owner, [], []);
        Assert.Empty(compilation.LookupNamespaceMembers(services, owner, "Value", false));
        Assert.Equal(0, services.SetupCount);
        Assert.Same(field, Assert.Single(compilation.LookupNamespaceMembers(services, owner, "Value", true)));
        Assert.Same(field, Assert.Single(compilation.LookupNamespaceMembers(services, owner, null, true)));

        SynthesizedNamespaceMembersClassSymbol Register(SyntaxNode node)
            => compilation.GetOrCreateNamespaceMembersContainer(services, owner, node, nativeIdentity);
    }

    [Fact]
    public void IndexedSourceNamespacesReuseParentsAndInvalidateCompletedMisses()
    {
        var first = SyntaxTree.ParseText("namespace Outer.Inner { func Read() {} }", path: "a.rvn");
        var second = SyntaxTree.ParseText("namespace Outer.Inner\nfunc Read(value: int) {}", path: "b.rvn");
        var services = new Services
        {
            SourceDeclarationsComplete = true,
            SourceDeclarationIndex = new([first, second], static node => node.ChildNodes(), static _ => false)
        };
        var compilation = Compilation.Create("Owner");
        Assert.Same(services.Namespace, compilation.GetOrCreateNamespaceSymbol(services, null));
        Assert.Same(services.Namespace, compilation.GetOrCreateNamespaceSymbol(services, "..."));
        Assert.Null(compilation.GetNamespaceSymbolCached(services, "Outer.Inner"));
        compilation.DeclareIndexedSourceNamespace(services, null, "Unknown");
        Assert.Empty(services.Namespace.GetMembers("Unknown"));
        compilation.DeclareIndexedSourceNamespace(services, null, "Outer");
        var outer = Assert.IsType<SourceNamespaceSymbol>(Assert.Single(services.Namespace.GetMembers("Outer")));
        Assert.Empty(outer.DeclaringSyntaxReferences);
        compilation.DeclareIndexedSourceNamespace(services, outer, "Inner");
        var inner = Assert.IsType<SourceNamespaceSymbol>(Assert.Single(outer.GetMembers("Inner")));
        Assert.Same(inner, compilation.GetNamespaceSymbolCached(services, "Outer.Inner"));
        Assert.Same(inner, compilation.GetOrCreateNamespaceSymbol(services, ".Outer..Inner."));
        Assert.Empty(Compilation.GetNamespaceFunctionDeclarations(services, inner, ""));
        var trees = new[] { first, second };
        Assert.Equal(trees, inner.Locations.Select(location => location.SourceTree));
        Assert.Equal(trees, inner.DeclaringSyntaxReferences.Select(reference => reference.SyntaxTree));
        Assert.Equal(trees, Compilation.GetNamespaceFunctionDeclarations(services, inner, "Read").Select(node => node.SyntaxTree));
    }

    [Fact]
    public void NamespaceMissesAreCachedOnlyAfterDeclarationCompletion()
    {
        var services = new Services();
        var compilation = Compilation.Create("Owner");
        Assert.Same(services.Namespace, Lookup(null));
        Assert.Same(services.Namespace, Lookup(""));
        Assert.Null(Lookup("Outer.Inner"));
        var outer = new SourceNamespaceSymbol("Outer", services.Assembly, services.Namespace, [], []);
        var inner = new SourceNamespaceSymbol("Inner", services.Assembly, outer, [], []);
        Assert.Same(inner, Lookup("Outer.Inner"));
        Assert.Same(inner, Lookup(".Outer..Inner."));
        services.SourceDeclarationsComplete = true;
        Assert.Null(Lookup("Later"));
        var later = new SourceNamespaceSymbol("Later", services.Assembly, services.Namespace, [], []);
        Assert.Null(Lookup("Later"));
        compilation.InvalidateNamespaceSymbolLookupCache();
        Assert.Same(later, Lookup("Later"));
        Assert.Null(Lookup("later"));

        NamespaceSymbol? Lookup(string? name) => compilation.GetNamespaceSymbolCached(services, name);
    }

    [Fact]
    public void NamespaceLookupPrefersSourceAndFallsBackToReferenceRoots()
    {
        var services = new Services();
        var compilation = Compilation.Create("Owner");
        var reference = Make<AssemblySymbol>(SymbolKind.Assembly, "External");
        var root = new SourceNamespaceSymbol("", reference, null, [], []);
        Set(reference, "get_GlobalNamespace", root);
        services.References = [reference];
        var local = new SourceNamespaceSymbol("Tools", services.Assembly, services.Namespace, [], []);
        var external = new SourceNamespaceSymbol("Tools", reference, root, [], []);
        var nested = new SourceNamespaceSymbol("IO", reference, external, [], []);
        Assert.Same(local, compilation.GetNamespaceSymbolCached(services, "Tools"));
        Assert.Same(nested, compilation.GetNamespaceSymbolCached(services, "Tools.IO"));
        Assert.Null(compilation.GetNamespaceMembersContainer(Make<NamespaceSymbol>(SymbolKind.Namespace, "Tools")));
    }

    [Fact]
    public void DefaultValueConstructorPreservesIdentityAndResolvesUnitLazily()
    {
        var services = new Services();
        var type = new SourceNamedTypeSymbol("Value", services.Object, TypeKind.Struct,
            services.Namespace, null, services.Namespace, [], []);
        var constructor = new SynthesizedDefaultValueTypeConstructorSymbol(type, services);
        Assert.Equal(0, services.UnitRequests);
        Assert.Equal(".ctor", constructor.Name);
        Assert.Equal(MethodKind.Constructor, constructor.MethodKind);
        Assert.Equal(Accessibility.Public, constructor.DeclaredAccessibility);
        Assert.True(constructor.IsImplicitlyDeclared);
        Assert.False(constructor.IsStatic);
        Assert.Same(type, constructor.ContainingType);
        Assert.Same(services.Assembly, constructor.ContainingAssembly);
        Assert.Same(services.Module, constructor.ContainingModule);
        Assert.Same(services.Unit, constructor.ReturnType);
        Assert.Equal(1, services.UnitRequests);
        Assert.Same(constructor, constructor.OriginalDefinition);
        Assert.Same(constructor, constructor.ConstructedFrom);
        Assert.Same(constructor, constructor.Construct());
        Assert.Throws<InvalidOperationException>(() => constructor.Construct(services.Object));
        Assert.Empty(constructor.Parameters);
        Assert.Empty(constructor.TypeParameters);
        Assert.Empty(constructor.TypeArguments);
        Assert.Empty(constructor.GetReturnTypeAttributes());
        Assert.Same(constructor, constructor.Accept(new MethodIdentityVisitor()));
        var visitor = new MethodVisitor();
        constructor.Accept(visitor);
        Assert.Same(constructor, visitor.Seen);
        Assert.Contains(constructor, type.GetMembers());
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void NamespaceContainerRetainsCliIdentityAndStaticShape(bool nativeIdentity)
    {
        var services = new Services();
        var container = new SynthesizedNamespaceMembersClassSymbol(services, services.Namespace, [], [], nativeIdentity);
        Assert.Equal(nativeIdentity, container.UsesNativeMemberIdentity);
        Assert.Equal("NamespaceMembers", container.MetadataName);
        Assert.True(((ICliRuntimeNamespaceContainer)container).IsRuntimeNamespaceContainer);
        Assert.True(container.IsStatic);
        Assert.True(container.IsAbstract);
        Assert.True(container.IsClosed);
        Assert.True(container.IsImplicitlyDeclared);
        Assert.Equal(Accessibility.Public, container.DeclaredAccessibility);
        Assert.Same(services.Object, container.BaseType);
        Assert.Same(services.Assembly, container.ContainingAssembly);
        Assert.Same(services.Module, container.ContainingModule);
        Assert.Contains(container, services.Namespace.GetMembers());
        Assert.Empty(container.GetAttributes());
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void NamespaceLookupPromotesSynthesizedMembersOnlyOnce(bool nativeIdentity)
    {
        var services = new Services();
        var owner = services.Namespace;
        var container = new SynthesizedNamespaceMembersClassSymbol(services, owner, [], [], nativeIdentity);
        var field = new SourceFieldSymbol("Value", services.Int, true, false, true, 42,
            container, container, owner, [], []);

        Assert.Same(field, Assert.Single(NamespaceMemberLookup.Lookup(owner, container, null)));
        Assert.Same(field, Assert.Single(NamespaceMemberLookup.Lookup(owner, container, "Value")));
        Assert.Empty(NamespaceMemberLookup.Lookup(owner, container, "Missing"));
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void DelegateOwnsConstructorAndInvokeParameters(bool explicitRefKinds)
    {
        var services = new Services();
        var types = ImmutableArray.Create<TypeSymbol>(services.Object, services.Int);
        var refKinds = explicitRefKinds ? ImmutableArray.Create(RefKind.None, RefKind.Ref) : default;
        var type = new SynthesizedDelegateTypeSymbol(services, "Generated", types, refKinds, services.Int, services.Namespace);
        Assert.Equal(TypeKind.Delegate, type.TypeKind);
        Assert.Same(services.MulticastDelegate, type.BaseType);
        Assert.True(type.IsClosed);
        Assert.True(type.IsImplicitlyDeclared);
        Assert.Equal(Accessibility.Internal, type.DeclaredAccessibility);
        Assert.Same(services.Int, type.ReturnType);
        Assert.Equal(types, type.ParameterTypes);
        Assert.Equal(refKinds, type.ParameterRefKinds);
        Assert.Same(services.Int, ((ISynthesizedDelegateSignature)type).ReturnType);
        Assert.Equal(MethodKind.Constructor, type.Constructor.MethodKind);
        Assert.Same(services.Void, type.Constructor.ReturnType);
        Assert.Collection(type.Constructor.Parameters,
            p => { Assert.Equal("target", p.Name); Assert.Same(services.Object, p.Type); },
            p => { Assert.Equal("method", p.Name); Assert.Same(services.IntPtr, p.Type); });
        Assert.Equal("Invoke", type.InvokeMethod.Name);
        Assert.True(type.InvokeMethod.IsVirtual);
        Assert.Equal(Accessibility.Public, type.InvokeMethod.DeclaredAccessibility);
        Assert.Same(services.Int, type.InvokeMethod.ReturnType);
        Assert.Collection(type.InvokeMethod.Parameters,
            p => { Assert.Equal("arg0", p.Name); Assert.Same(services.Object, p.Type); Assert.Equal(RefKind.None, p.RefKind); },
            p => { Assert.Equal("arg1", p.Name); Assert.Same(services.Int, p.Type); Assert.Equal(explicitRefKinds ? RefKind.Ref : RefKind.None, p.RefKind); });
        foreach (var method in new[] { type.Constructor, type.InvokeMethod })
        {
            Assert.Contains(method, type.GetMembers());
            Assert.Same(type, method.ContainingType);
            Assert.All(method.Parameters, parameter => Assert.Same(method, parameter.ContainingSymbol));
        }
        Assert.Contains(type, services.Namespace.GetMembers());
    }

    [Theory]
    [InlineData(false)]
    [InlineData(true)]
    public void DelegateAllowsDefaultOrEmptyParameterCollections(bool defaultParameters)
    {
        var services = new Services();
        var type = new SynthesizedDelegateTypeSymbol(services, "Empty", defaultParameters ? default : [], default,
            services.Void, services.Namespace);
        Assert.Empty(type.InvokeMethod.Parameters);
        Assert.Equal(2, type.Constructor.Parameters.Length);
    }

    private sealed class MethodIdentityVisitor : SymbolVisitor<Symbol>
    {
        public override Symbol VisitMethod(MethodSymbol symbol) => symbol;
    }

    private sealed class MethodVisitor : SymbolVisitor
    {
        internal MethodSymbol? Seen { get; private set; }
        public override void VisitMethod(MethodSymbol symbol) => Seen = symbol;
    }

    private sealed class Services : IntrinsicTypeServices, NamespaceLookupServices, SourceNamespaceServices
    {
        public SourceNamespaceSymbol SourceGlobalNamespace => Namespace;
        public SourceDeclarationIndex SourceDeclarationIndex { get; init; } = new([], static node => node.ChildNodes(), static _ => false);
        public NamespaceSymbol GlobalNamespace => Namespace;
        public bool SourceDeclarationsComplete { get; set; }
        public ImmutableArray<AssemblySymbol> References { get; set; } = [];
        public int SetupCount { get; private set; }
        public void EnsureSetup() => SetupCount++;

        public AssemblySymbol Assembly { get; } = Make<AssemblySymbol>(SymbolKind.Assembly, "Owner");
        internal ModuleSymbol Module { get; } = Make<ModuleSymbol>(SymbolKind.Module, "Owner");
        internal SourceNamespaceSymbol Namespace { get; }
        internal NamedTypeSymbol Object { get; } = Type(SpecialType.System_Object);
        internal NamedTypeSymbol Unit { get; } = Type(SpecialType.System_Unit);
        internal NamedTypeSymbol Void { get; } = Type(SpecialType.System_Void);
        internal NamedTypeSymbol Int { get; } = Type(SpecialType.System_Int32);
        internal NamedTypeSymbol IntPtr { get; } = Type(SpecialType.System_IntPtr);
        internal NamedTypeSymbol MulticastDelegate { get; } = Type(SpecialType.System_MulticastDelegate);
        internal int UnitRequests { get; private set; }
        public RuntimeUnitContract? RuntimeUnitContract => null;
        public NamedTypeSymbol? ResolveRuntimeUnitType() => null;

        internal Services()
        {
            Set(Assembly, "get_ContainingModule", Module);
            Set(Module, "get_ContainingAssembly", Assembly);
            Namespace = new SourceNamespaceSymbol("", Assembly, null, [], []);
        }

        private static NamedTypeSymbol Type(SpecialType special)
        {
            var type = Make<NamedTypeSymbol>(SymbolKind.Type, special.ToString());
            Set(type, "get_SpecialType", special);
            Set(type, "get_IsRefLikeType", false);
            return type;
        }

        public NamedTypeSymbol GetSpecialType(SpecialType type)
        {
            if (type == SpecialType.System_Unit) UnitRequests++;
            return type switch
            {
                SpecialType.System_Object => Object,
                SpecialType.System_Unit => Unit,
                SpecialType.System_Void => Void,
                SpecialType.System_Int32 => Int,
                SpecialType.System_IntPtr => IntPtr,
                SpecialType.System_MulticastDelegate => MulticastDelegate,
                _ => throw new InvalidOperationException(type.ToString())
            };
        }
    }
}
