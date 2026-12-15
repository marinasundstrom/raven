using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

using BaseBinder = Raven.CodeAnalysis.Binder;
using ScopeRuntime = Raven.CodeAnalysis.BinderRuntime;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public sealed class BinderInstanceTests
{
    [Fact]
    public void ChildBindsLocalTypeThroughParentNamespace()
    {
        var runtime = CreateRuntime();
        var scope = Make<NamespaceSymbol>(SymbolKind.Namespace, "Library");
        var item = Definition("Item", 0);
        Set(scope, "get_IsGlobalNamespace", false);
        Set(scope, "LookupType", item);
        var parent = new Scope(runtime) { Namespace = scope };
        var child = new Scope(runtime, parent);

        Assert.Same(parent, child.ParentBinder);
        Assert.Same(scope, child.CurrentNamespace);
        Assert.NotSame(parent.Diagnostics, child.Diagnostics);
        Assert.Same(item, child.BindType(Parse("Item")).ResolvedType);
        Assert.True(child.TryResolveNamedTypeFromTypeSyntax(Parse("Item"), out var resolved));
        Assert.Same(item, resolved);
        Assert.True(child.Diagnostics.IsEmpty);
    }

    [Fact]
    public void SubstitutionWinsWithoutConsultingTheNamespace()
    {
        var runtime = CreateRuntime();
        var type = Definition("Item", 0);
        var options = new BaseBinder.TypeResolutionOptions
        {
            ImportedScopesOverride = [],
            TypeParameterSubstitutions = new Dictionary<string, TypeSymbol> { ["T"] = type }
        };
        var binder = new Scope(runtime);

        Assert.Same(type, binder.BindType(Parse("T"), options).ResolvedType);
        Assert.True(binder.TryBindNamedTypeFromTypeSyntax(Parse("T"), out var named, options));
        Assert.Same(type, named);
    }

    [Fact]
    public void SuppressedThenReportingQuerySharesTheSuppliedBag()
    {
        var runtime = CreateRuntime();
        var diagnostics = new DiagnosticBag();
        var binder = new Scope(runtime, diagnostics: diagnostics);
        var syntax = Parse("Missing");
        var options = new BaseBinder.TypeResolutionOptions { ImportedScopesOverride = [] };
        Set(runtime, "GetTypeByMetadataName", null);

        Assert.False(binder.TryBindNamedTypeFromTypeSyntax(syntax, out var missing, options));
        Assert.Null(missing);
        Assert.True(diagnostics.IsEmpty);
        Assert.False(diagnostics.IsReportingDisabled);

        Assert.False(binder.TryBindNamedTypeFromTypeSyntax(syntax, out missing, options, reportDiagnostics: true));
        Assert.Null(missing);
        var diagnostic = Assert.Single(diagnostics.AsEnumerable());
        Assert.Equal("RAV0103", diagnostic.Id);
        Assert.Equal(syntax.Span, diagnostic.Location.SourceSpan);
    }

    [Theory]
    [InlineData(true, false, true)]
    [InlineData(false, true, true)]
    [InlineData(false, false, false)]
    public void UnsafePermissionCombinesCompilationAndParentScope(bool option, bool context, bool expected)
    {
        var runtime = CreateRuntime();
        Set(runtime, "get_Options", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary).WithAllowUnsafe(option));
        var parent = new Scope(runtime) { UnsafeContext = context };
        Assert.Equal(expected, new Scope(runtime, parent).UnsafeEnabled);
    }

    [Fact]
    public void LocalGenericFamilyFiltersInaccessibleTypesAndUsesNearestOwner()
    {
        var runtime = CreateRuntime();
        var owner = Definition("Owner", 0);
        var scope = Make<NamespaceSymbol>(SymbolKind.Namespace, "Library");
        var hidden = Definition("Item", 1);
        var visible = Definition("Item", 1);
        var fallback = Definition("Item", 0);
        Set(scope, "get_IsGlobalNamespace", false);
        Set(scope, "GetMembers", ImmutableArray.Create<Symbol>(hidden, visible, fallback));
        Set(scope, "LookupType", fallback);
        Set(runtime, "IsAccessible", new Func<object?[]?, object?>(args =>
        {
            Assert.Same(owner, args![1]);
            Assert.Null(args[2]);
            return !ReferenceEquals(hidden, args[0]);
        }));
        var parent = new Scope(runtime) { Namespace = scope, Owner = owner };
        var binder = new Scope(runtime, parent);

        Assert.Same(visible, binder.Find("Item", 1));
        Assert.Same(fallback, binder.Find("Item", 0));
        Assert.Null(binder.Find("Item", 2));
    }

    [Fact]
    public void ChildUsesCompilationLookupForIndexedNamespace()
    {
        var runtime = CreateRuntime();
        var scope = Make<NamespaceSymbol>(SymbolKind.Namespace, "Library");
        var nested = Make<NamespaceSymbol>(SymbolKind.Namespace, "Nested");
        Set(scope, "get_IsGlobalNamespace", false);
        Set(runtime, "get_SymbolLookup", new CompilationSymbolLookup(runtime));
        Set(runtime, "DeclareIndexedSourceNamespace", new Func<object?[]?, object?>(args =>
        {
            Assert.Same(scope, args![0]);
            Assert.Equal("Nested", args[1]);
            Set(scope, "LookupNamespace", nested);
            return null;
        }));
        var parent = new Scope(runtime) { Namespace = scope };

        Assert.Same(nested, new Scope(runtime, parent).LookupNamespace("Nested"));
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void InternalSymbolsFromPreviousSubmissionsBypassOrdinaryAccessChecks(bool previous)
    {
        var runtime = CreateRuntime();
        var current = Make<AssemblySymbol>(SymbolKind.Assembly, "Current");
        var assembly = Make<AssemblySymbol>(SymbolKind.Assembly, "Library");
        var symbol = Definition("Item", 0);
        Set(symbol, "get_DeclaredAccessibility", Accessibility.Internal);
        Set(symbol, "get_ContainingAssembly", assembly);
        Set(runtime, "IsPreviousSubmissionAssembly", new Func<object?[]?, object?>(args =>
        {
            Assert.Same(assembly, Assert.Single(args!));
            return previous;
        }));
        if (!previous)
        {
            Set(runtime, "get_Assembly", current);
            Set(runtime, "IsAccessible", new Func<object?[]?, object?>(args =>
            {
                Assert.Same(current, args![1]);
                return false;
            }));
        }

        Assert.Equal(previous, new Scope(runtime).IsSymbolAccessible(symbol));
    }

    private sealed class Scope(ScopeRuntime runtime, BaseBinder? parent = null, DiagnosticBag? diagnostics = null)
        : BaseBinder(parent, diagnostics)
    {
        public NamespaceSymbol? Namespace { get; init; }
        public Symbol? Owner { get; init; }
        public bool UnsafeContext { get; init; }
        protected override ScopeRuntime BindingRuntime => runtime;
        public override NamespaceSymbol? DeclaredNamespace => Namespace;
        public override Symbol? ContainingSymbol => Owner;
        protected override bool IsInUnsafeContext => UnsafeContext || base.IsInUnsafeContext;
        public bool UnsafeEnabled => IsUnsafeEnabled;
        public NamedTypeSymbol? Find(string name, int arity) => FindAccessibleNamedType(name, arity);
    }

    private static ScopeRuntime CreateRuntime()
    {
        var runtime = Make<ScopeRuntime>(SymbolKind.Assembly, "Compilation");
        Set(runtime, "get_GlobalNamespace", Make<NamespaceSymbol>(SymbolKind.Namespace, ""));
        Set(runtime, "get_IsSourceNamespaceLookupDeclarationCompletionSuppressed", false);
        Set(runtime, "get_AllowNullableValueTypes", true);
        Set(runtime, "get_ErrorTypeSymbol", Make<TypeSymbol>(SymbolKind.Type, "Error", TypeKind.Error));
        Set(runtime, "NormalizeResolvedTypeForTarget", new Func<object?[]?, object?>(args =>
            ((TypeSymbol)args![0]!, (NamedTypeSymbol?)args[1])));
        return runtime;
    }

    private static NamedTypeSymbol Definition(string name, int arity)
    {
        var type = Named("Library", name);
        Set(type, "get_Arity", arity);
        Set(type, "get_TypeParameters", arity == 0 ? ImmutableArray<TypeParameterSymbol>.Empty : ImmutableArray.Create(Parameter("T", 0)));
        Set(type, "get_ConstructedFrom", null);
        Set(type, "get_DeclaredAccessibility", Accessibility.Public);
        return type;
    }

    private static TypeSyntax Parse(string text) =>
        SyntaxTree.ParseText($"let item: {text} = null").GetRoot().DescendantNodes().OfType<TypeSyntax>().First();
}
