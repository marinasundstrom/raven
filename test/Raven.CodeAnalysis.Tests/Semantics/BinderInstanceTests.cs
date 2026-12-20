using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

using BaseBinder = Raven.CodeAnalysis.Binder;
using LocalScope = Raven.CodeAnalysis.LocalScopeBinder;
using NamespaceScope = Raven.CodeAnalysis.NamespaceBinder;
using ScopeRuntime = Raven.CodeAnalysis.BinderRuntime;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public sealed class BinderInstanceTests
{
    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void DeclarationCachePublishesOneResultAcrossConcurrentQueries(bool found)
    {
        var factory = new SymbolFactory();
        var key = new DeclKey(SymbolKind.Type, "Item", 0, null, []);
        var node = SyntaxFactory.IdentifierName("Item");
        var expected = found ? Definition("Item", 0) : null;
        var binder = new DeclarationBinder(expected);
        Parallel.For(0, 32, _ => Assert.Same(expected, factory.GetOrCreate(key, binder, node)));
        Assert.Equal(1, binder.Calls);
    }

    private sealed class DeclarationBinder(Symbol? result) : BaseBinder(null)
    {
        public int Calls;

        public override Symbol? BindDeclaredSymbol(SyntaxNode node)
        {
            Interlocked.Increment(ref Calls);
            return result;
        }
    }

    [Fact]
    public void TypeScopeChecksOwnerAndParametersBeforeLookingUpNestedTypes()
    {
        var owner = Definition("Owner", 1);
        var nested = Definition("Nested", 0);
        Set(owner, "GetTypeMembers", ImmutableArray.Create(nested));
        ((IdentityProxy)owner).ReadOnce.Add("GetTypeMembers");

        Assert.Same(owner, TypeScopeLookup.LocalType(owner, "Owner"));
        Assert.Same(owner.TypeParameters[0], TypeScopeLookup.LocalType(owner, "T"));
        Assert.Same(nested, TypeScopeLookup.LocalType(owner, "Nested"));
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void TypeScopeEnumeratesBasesAndOptionalParentOnlyOnDemand(bool includeParent)
    {
        var owner = Definition("Owner", 0);
        var inherited = Definition("Base", 0);
        var first = Make<FieldSymbol>(SymbolKind.Field, "Value");
        var second = Make<FieldSymbol>(SymbolKind.Field, "Value");
        var outer = Make<FieldSymbol>(SymbolKind.Field, "Value");
        var parent = new ParentScope(outer);
        var scope = new Scope(CreateRuntime(), parent);
        var members = TypeScopeLookup.Members(scope, owner, "Value", includeParent);

        Set(owner, "GetMembers", ImmutableArray.Create<Symbol>(first));
        using var iterator = members.GetEnumerator();
        Assert.True(iterator.MoveNext());
        Assert.Same(first, iterator.Current);
        Set(owner, "get_BaseType", inherited);
        Set(inherited, "GetMembers", ImmutableArray.Create<Symbol>(second));
        Assert.True(iterator.MoveNext());
        Assert.Same(second, iterator.Current);
        Assert.False(parent.Queried);
        Set(inherited, "get_BaseType", null);
        Assert.Equal(includeParent, iterator.MoveNext());
        Assert.Equal(includeParent, parent.Queried);
        if (includeParent)
        {
            Assert.Same(outer, iterator.Current);
            Assert.False(iterator.MoveNext());
        }
    }

    private sealed class ParentScope(Symbol member) : BaseBinder(null)
    {
        public bool Queried { get; private set; }

        public override IEnumerable<Symbol> LookupSymbols(string name)
        {
            Queried = true;
            return [member];
        }
    }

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

    [Fact]
    public void NamespaceBinderSharesRuntimeAndCachesOnlyAfterDeclaration()
    {
        var runtime = CreateRuntime();
        var ns = Make<NamespaceSymbol>(SymbolKind.Namespace, "Library");
        var root = new Scope(runtime);
        var binder = new NamespaceScope(root, ns);
        var declaration = SyntaxTree.ParseText("namespace Library {}").GetRoot().DescendantNodes()
            .OfType<BaseNamespaceDeclarationSyntax>().Single();
        Assert.Same(ns, binder.BindDeclaredSymbol(declaration));
        Assert.Same(ns, binder.CurrentNamespace);
        Assert.Empty(binder.DeclaredTypes);

        var queries = 0;
        Set(runtime, "get_SourceDeclarationsDeclared", false);
        Set(runtime, "get_ReferencedAssemblySymbols", ImmutableArray<AssemblySymbol>.Empty);
        Set(runtime, "get_SymbolLookup", new CompilationSymbolLookup(runtime));
        Set(runtime, "EnsureSourceExtensionScopeDeclared", new Func<object?[]?, object?>(args =>
        {
            Assert.Same(ns, Assert.Single(args!));
            queries++;
            return null;
        }));
        Assert.Empty(binder.LookupExtensionMethodsByName("Read"));
        Set(runtime, "get_SourceDeclarationsDeclared", true);
        Assert.Empty(binder.LookupExtensionMethodsByName("Read"));
        Assert.Empty(binder.LookupExtensionMethodsByName("Read"));
        Assert.Equal(2, queries);
    }

    [Theory]
    [InlineData(RefKind.None)]
    [InlineData(RefKind.Ref)]
    [InlineData(RefKind.In)]
    [InlineData(RefKind.Out)]
    [InlineData(RefKind.RefReadOnly)]
    [InlineData(RefKind.RefReadOnlyParameter)]
    public void FailedReferenceBindingRetainsRefKindAndReportsToBothBags(RefKind kind)
    {
        var runtime = CreateRuntime();
        Set(runtime, "GetTypeByMetadataName", null);
        var binder = new Scope(runtime);
        var extra = new DiagnosticBag();
        var options = new BaseBinder.TypeResolutionOptions { ImportedScopesOverride = [] };
        var result = binder.BindTypeSyntaxAndReport(Parse("Missing"), options, kind, extra);
        Assert.Equal(TypeKind.Error, result.TypeKind);
        Assert.Equal(kind != RefKind.None, result is RefTypeSymbol);
        Assert.Same(Assert.Single(binder.Diagnostics.AsEnumerable()), Assert.Single(extra.AsEnumerable()));
    }

    [Fact]
    public void DeclarationReportsConstraintFailureCachedBySpeculativeQuery()
    {
        var runtime = CreateRuntime();
        Set(runtime, "get_Options", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary).WithAllowUnsafe(false));
        var owner = Make<MethodSymbol>(SymbolKind.Method, "Read");
        var syntax = Parse("*int");
        var parameter = new SourceTypeParameterSymbol("T", owner, null, null, [], [], 0,
            TypeParameterConstraintKind.TypeConstraint, [syntax.GetReference()], VarianceKind.None);
        Set(owner, "get_TypeParameters", ImmutableArray.Create<TypeParameterSymbol>(parameter));
        var binder = new Scope(runtime) { Owner = owner };
        ExtensionConstraintServices services = binder;
        using (binder.Diagnostics.CreateNonReportingScope())
            services.ResolveConstraints([parameter]);
        Assert.Empty(binder.Diagnostics.AsEnumerable());
        Assert.Equal(TypeKind.Error, Assert.Single(parameter.ConstraintTypes).TypeKind);

        services.ResolveConstraints([parameter]);
        var diagnostic = Assert.Single(binder.Diagnostics.AsEnumerable());
        Assert.Equal("RAV1911", diagnostic.Id);
        Assert.Equal(syntax.Span, diagnostic.Location.SourceSpan);
    }

    [Fact]
    public void ConstraintUsesDeclaringParameterRatherThanShadowingCaller()
    {
        var runtime = CreateRuntime();
        var owner = Make<MethodSymbol>(SymbolKind.Method, "Read");
        var declared = Parameter("T", 0);
        Set(declared, "get_DeclaredAccessibility", Accessibility.NotApplicable);
        var parameter = new SourceTypeParameterSymbol("U", owner, null, null, [], [], 1,
            TypeParameterConstraintKind.TypeConstraint, [Parse("T").GetReference()], VarianceKind.None);
        Set(owner, "get_TypeParameters", ImmutableArray.Create<TypeParameterSymbol>(declared, parameter));
        var caller = Make<MethodSymbol>(SymbolKind.Method, "Caller");
        Set(caller, "get_IsExtensionMethod", false);
        Set(caller, "get_TypeParameters", ImmutableArray.Create(Parameter("T", 0)));
        Set(runtime, "IsAccessible", true);
        var binder = new Scope(runtime) { Owner = caller };
        binder.EnsureTypeParameterConstraintTypesResolved([parameter]);
        Assert.Same(declared, Assert.Single(parameter.ConstraintTypes));
        Assert.True(binder.Diagnostics.IsEmpty);
    }

    [Fact]
    public void MissingConstraintSyntaxPreservesLaterDiagnosticPositions()
    {
        var runtime = CreateRuntime();
        Set(runtime, "get_Options", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary).WithAllowUnsafe(false));
        var owner = Make<MethodSymbol>(SymbolKind.Method, "Read");
        var missing = SyntaxTree.ParseText("").GetRoot().GetReference();
        var syntax = Parse("*int");
        var parameter = new SourceTypeParameterSymbol("T", owner, null, null, [], [], 0,
            TypeParameterConstraintKind.TypeConstraint, [missing, syntax.GetReference()], VarianceKind.None);
        Set(owner, "get_TypeParameters", ImmutableArray.Create<TypeParameterSymbol>(parameter));
        var binder = new Scope(runtime) { Owner = owner };
        using (binder.Diagnostics.CreateNonReportingScope())
            binder.EnsureTypeParameterConstraintTypesResolved([parameter]);

        Assert.Equal(2, parameter.ConstraintTypes.Length);
        Assert.All(parameter.ConstraintTypes, type => Assert.Equal(TypeKind.Error, type.TypeKind));
        binder.EnsureTypeParameterConstraintTypesResolved([parameter]);
        Assert.Equal(syntax.Span, Assert.Single(binder.Diagnostics.AsEnumerable()).Location.SourceSpan);
    }

    [Fact]
    public void ExtensionBindingUsesRecursiveConstraintSubstitution()
    {
        ExtensionConstraintServices services = new Scope(CreateRuntime());
        var parameter = Parameter("T", 0);
        var argument = Definition("Item", 0);
        var array = new ArrayTypeSymbolImplementation(null, parameter, null, null, null, [], 1, 4);
        var result = Assert.IsAssignableFrom<ArrayTypeSymbol>(services.SubstituteConstraint(array,
            new Dictionary<TypeParameterSymbol, TypeSymbol> { [parameter] = argument }));

        Assert.Same(argument, result.ElementType);
        Assert.Equal(4, result.FixedLength);
        Assert.Same(parameter, array.ElementType);
    }

    [Theory]
    [InlineData(0)]
    [InlineData(1)]
    [InlineData(2)]
    [InlineData(3)]
    [InlineData(4)]
    public void SymbolQueryStopsAtFirstMatch(int match)
    {
        var binder = new ReferenceScope(CreateRuntime())
        {
            Declaration = match == 0 ? Named("Source", "Item") : null,
            Value = match == 1 ? Make<Symbol>(SymbolKind.Field, "Item") : null,
            Type = match == 2 ? Definition("Item", 0) : null,
            Namespace = match == 3 ? Make<NamespaceSymbol>(SymbolKind.Namespace, "Item") : null
        };
        var result = binder.BindSymbol(Parse("Item"));

        Assert.Same(binder.Declaration ?? binder.Value ?? (Symbol?)binder.Type ?? binder.Namespace, result.Symbol);
        Assert.Equal(new[] { "declared", "symbol", "type", "namespace" }.Take(match + 1), binder.Queries);
        Assert.False(result.CandidateSymbols.IsDefault);
    }

    [Fact]
    public void RightIdentifierResolvesQualifiedTypeBeforeUnqualifiedValue()
    {
        var runtime = CreateRuntime();
        var scope = Make<NamespaceSymbol>(SymbolKind.Namespace, "Tools");
        var type = Definition("Item", 0);
        Set(scope, "GetMembers", ImmutableArray.Create<Symbol>(type));
        Set(runtime, "GetTypeByMetadataName", type);
        var binder = new ReferenceScope(runtime) { Namespace = scope, Value = Named("Other", "Item") };
        var name = Assert.IsType<QualifiedNameSyntax>(Parse("Tools.Item"));

        Assert.Same(type, binder.BindReferencedSymbol(name).Symbol);
        Assert.Same(type, binder.BindReferencedSymbol(name.Right).Symbol);
        Assert.DoesNotContain("symbol", binder.Queries);
        Assert.True(binder.Diagnostics.IsEmpty);
    }

    [Fact]
    public void FailedTypeQueryRestoresDiagnosticReporting()
    {
        var runtime = CreateRuntime();
        Set(runtime, "get_Options", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary).WithAllowUnsafe(false));
        var binder = new Scope(runtime);
        var syntax = Parse("*int");

        Assert.False(binder.BindReferencedSymbol(syntax).Success);
        Assert.True(binder.Diagnostics.IsEmpty);
        binder.BindTypeSyntaxAndReport(syntax);
        Assert.Equal(syntax.Span, Assert.Single(binder.Diagnostics.AsEnumerable()).Location.SourceSpan);
    }

    [Theory]
    [InlineData("item", "identifier", true)]
    [InlineData("obj.Item", "access", false)]
    [InlineData("obj.Item", "access", true)]
    [InlineData(".Item", "binding", false)]
    [InlineData(".Item", "binding", true)]
    [InlineData("Read()", "invocation", false)]
    [InlineData("Read()", "invocation", true)]
    public void ExpressionQueryDispatchesToTheSpecificHook(string text, string expected, bool nested)
    {
        var parent = new ExpressionScope(CreateRuntime()) { Value = Named("Source", "Item") };
        BaseBinder binder = nested ? new LocalScope(new LocalScope(parent)) : parent;
        var root = SyntaxTree.ParseText(text).GetRoot();
        var statement = Assert.IsType<GlobalStatementSyntax>(Assert.Single(root.Members));
        var expression = Assert.IsType<ExpressionStatementSyntax>(statement.Statement).Expression;

        Assert.Same(parent.Value, binder.BindReferencedSymbol(expression).Symbol);
        Assert.Equal(expected, Assert.Single(parent.Queries));
    }

    private sealed class ExpressionScope(ScopeRuntime runtime) : ReferenceScope(runtime)
    {
        internal override SymbolInfo BindIdentifierReference(IdentifierNameSyntax node)
        {
            Queries.Add("identifier");
            return new SymbolInfo(Value);
        }
    }

    private class ReferenceScope(ScopeRuntime runtime) : BaseBinder(null)
    {
        protected override ScopeRuntime BindingRuntime => runtime;
        public List<string> Queries { get; } = [];
        public Symbol? Declaration { get; init; }
        public Symbol? Value { get; init; }
        public TypeSymbol? Type { get; init; }
        public NamespaceSymbol? Namespace { get; init; }

        public override Symbol? BindDeclaredSymbol(SyntaxNode node) => Record("declared", Declaration);
        public override Symbol? LookupSymbol(string name) => Record("symbol", Value);
        public override TypeSymbol? LookupType(string name) => Record("type", Type);
        public override NamespaceSymbol? LookupNamespace(string name) => Record("namespace", Namespace);

        internal override SymbolInfo BindMemberAccessReference(MemberAccessExpressionSyntax node)
            => new(Record("access", Value));

        internal override SymbolInfo BindMemberBindingReference(MemberBindingExpressionSyntax node)
            => new(Record("binding", Value));

        internal override SymbolInfo BindInvocationReference(InvocationExpressionSyntax node)
            => new(Record("invocation", Value));

        private T Record<T>(string query, T result)
        {
            Queries.Add(query);
            return result;
        }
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
