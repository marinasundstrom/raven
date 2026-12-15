using System.Collections.Immutable;
using System.Threading;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

using DeclarationBinder = Raven.CodeAnalysis.BlockDeclarationBinder;
using LocalInitializerBinding = Raven.CodeAnalysis.LocalInitializerBinding;
using ScopeRuntime = Raven.CodeAnalysis.BinderRuntime;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public sealed class StatementDeclarationBindingTests
{
    [Fact]
    public void BlockQueriesSeedOnlyEarlierDeclarationsAndReuseProgress()
    {
        var root = Parse("""
            func Read() {
                let first = 1
                let _ = Skip()
                use stream = Open()
                use scopedItem = Open() in { }
                let (x, y) = pair
                func Nested() {}
                class Local {}
                let stop = first
                let after = stop
            }
            """);
        var binder = new Scope();
        var stop = Variable(root, "stop");
        binder.Seed(stop);
        Assert.Equal(["seed first", "seed stream", "pattern", "function Nested", "type"], binder.Events);
        binder.Events.Clear();
        binder.Seed(stop);
        binder.Seed(Variable(root, "first"));
        Assert.Empty(binder.Events);
        binder.Seed(Variable(root, "after"));
        Assert.Equal(["seed stop"], binder.Events);
        Assert.Equal(1, binder.TrackedParents);
    }

    [Fact]
    public void GlobalQueriesSkipTypeMembersAndDoNotInferInitializers()
    {
        var root = Parse("""
            let first = 1
            class Other {}
            func Read() {}
            let stop = first
            let later = 3
            """);
        var binder = new Scope();
        binder.EnsurePrecedingStatementContextForSemanticQuery(Variable(root, "stop"));
        binder.EnsurePrecedingStatementContextForSemanticQuery(Variable(root, "stop"));
        Assert.Equal(["seed first", "function Read"], binder.Events);
    }

    [Fact]
    public void SemanticQueriesDeclareBeforeInferringAndSkipCompleteAndAnnotatedLocals()
    {
        var root = Parse("""
            func Read() {
                let ready = 1
                let annotated: int = 2
                let missing = ready
                let broken = Unknown()
                let stop = missing
            }
            """);
        var binder = new Scope();
        var stop = Variable(root, "stop");
        binder.Record(Variable(root, "ready"), CompleteType());
        binder.Record(Variable(root, "broken"), Make<ErrorTypeSymbol>(SymbolKind.Type, "Error", TypeKind.Error));
        binder.EnsurePrecedingStatementContextForSemanticQuery(stop);
        Assert.Equal(["seed ready", "seed annotated", "seed missing", "seed broken", "infer missing", "infer broken"], binder.Events);

        binder.Events.Clear();
        binder.Record(Variable(root, "missing"), CompleteType());
        binder.Record(Variable(root, "broken"), CompleteType());
        binder.EnsurePrecedingStatementContextForSemanticQuery(stop);
        Assert.Empty(binder.Events);
    }

    [Fact]
    public void StandaloneDeclarationKeepsPrecedingLookupEnabled()
    {
        var root = Parse("var a = 1, b = 2");
        var binder = new Scope();
        binder.EnsureStatementDeclarations(root.DescendantNodes().OfType<LocalDeclarationStatementSyntax>().Single());
        Assert.Equal(["standalone a", "standalone b"], binder.Events);
    }

    [Theory]
    [InlineData(true, 2, true)]
    [InlineData(false, 0, true)]
    [InlineData(false, 1, true)]
    [InlineData(false, 2, false)]
    public void OnlyCompleteTypesCanUpgradeAnIncompleteLocal(bool unbound, int argumentCount, bool incomplete)
    {
        var generic = Named("Core", "Pair");
        Set(generic, "get_Arity", 2);
        Set(generic, "get_IsUnboundGenericType", unbound);
        Set(generic, "get_TypeParameters", ImmutableArray.Create(Parameter("A", 0), Parameter("B", 1)));
        Set(generic, "get_TypeArguments", Enumerable.Repeat<TypeSymbol>(CompleteType(), argumentCount).ToImmutableArray());
        var error = Make<ErrorTypeSymbol>(SymbolKind.Type, "Error", TypeKind.Error);
        Assert.Equal(incomplete, Scope.CanUpgrade(generic, CompleteType()));
        Assert.Equal(!incomplete, Scope.CanUpgrade(error, generic));
        Assert.False(Scope.CanUpgrade(CompleteType(), generic));
    }

    [Theory]
    [InlineData("let", false, ScopedKind.None)]
    [InlineData("var", true, ScopedKind.None)]
    [InlineData("val", false, ScopedKind.None)]
    [InlineData("scoped let", false, ScopedKind.ScopedValue)]
    public void ShallowAnnotatedLocalRetainsSourceAndBindingKind(string keyword, bool mutable, ScopedKind scoped)
    {
        var node = Variable(Parse($"{keyword} item: int = Read()"), "item");
        var binder = new Scope();
        var local = Assert.IsAssignableFrom<LocalSymbol>(binder.TryDeclareLocalSymbolShallow(node));
        Assert.Same(binder.Item, local.Type);
        Assert.Same(binder.ContainingSymbol, local.ContainingSymbol);
        Assert.Equal(mutable, local.IsMutable);
        Assert.False(local.IsConst);
        Assert.Equal(scoped, local.ScopedKind);
        Assert.Equal(node.Identifier.Span, Assert.Single(local.Locations).SourceSpan);
        Assert.Same(node, Assert.Single(local.DeclaringSyntaxReferences).GetSyntax());
        Assert.Same(local, binder.TryDeclareLocalSymbolShallow(node));
        Assert.Same(local, binder.Current);
        Assert.Equal(1, binder.Version);
        Assert.Equal(["validate"], binder.Events);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void ShallowLookupDefersNewConstantsToInitializerEvaluation(bool allowInitializer)
    {
        var node = Variable(Parse("const item: int = 40 + 2"), "item");
        var binder = new Scope();
        Assert.Null(binder.TryDeclareLocalSymbolShallow(node, allowInitializerBinding: allowInitializer));
        Assert.Equal(0, binder.Version);
        Assert.Empty(binder.Events);
    }

    [Theory]
    [InlineData("Read()")]
    [InlineData("1 + Read()")]
    [InlineData("func() => 1")]
    public void SeedingDefersCallsAndClosuresThenUpgradesFromAvailableType(string initializer)
    {
        var node = Variable(Parse($"let item = {initializer}"), "item");
        var binder = new Scope();
        binder.Available = new TypeInfo(null, binder.Item);
        var placeholder = binder.TryDeclareLocalSymbolShallow(node, allowInitializerBinding: false);
        Assert.Same(binder.Error, placeholder!.Type);
        Assert.Same(placeholder, binder.TryDeclareLocalSymbolShallow(node, allowInitializerBinding: false));
        Assert.Empty(binder.Events);

        var upgraded = binder.TryDeclareLocalSymbolShallow(node, allowBoundInitializerBinding: false);
        Assert.NotSame(placeholder, upgraded);
        Assert.Same(binder.Item, upgraded!.Type);
        Assert.Same(upgraded, binder.Current);
        Assert.Same(upgraded, binder.TryDeclareLocalSymbolShallow(node));
        Assert.Equal(2, binder.Version);
        Assert.Equal(["available", "validate"], binder.Events);
    }

    [Fact]
    public void SeedingMayUseAvailableSimpleInitializer()
    {
        var node = Variable(Parse("let item = 1"), "item");
        var binder = new Scope();
        binder.Available = new TypeInfo(binder.Item, null);
        Assert.Same(binder.Item, binder.TryDeclareLocalSymbolShallow(node, allowInitializerBinding: false)!.Type);
        Assert.Equal(["available", "validate"], binder.Events);
    }

    [Fact]
    public void BoundFallbackIsSpeculativeAndRequiresAnInvocation()
    {
        var binder = new Scope();
        var node = Variable(Parse("let item = Read()"), "item");
        Assert.Null(binder.TryDeclareLocalSymbolShallow(node, allowBoundInitializerBinding: false));
        Assert.Null(binder.TryDeclareLocalSymbolShallow(Variable(Parse("let item = unknown"), "item")));
        Assert.Equal(["available", "available"], binder.Events);
        binder.Events.Clear();
        var local = binder.TryDeclareLocalSymbolShallow(node);
        Assert.Same(binder.Item, local!.Type);
        Assert.Equal(["available", "bind", "validate"], binder.Events);
        Assert.False(binder.Diagnostics.IsReportingDisabled);
    }

    [Fact]
    public void MethodWithGenericNameSuppressesConstructorShortcut()
    {
        var binder = new Scope { Method = Make<MethodSymbol>(SymbolKind.Method, "Box") };
        var node = Variable(Parse("let item = Box<int>()"), "item");
        Assert.Null(binder.TryDeclareLocalSymbolShallow(node, allowBoundInitializerBinding: false));
        Assert.Equal(["lookup Box", "available"], binder.Events);
    }

    [Fact]
    public void ActiveLocalIsReusedOnlyForTheSameDeclarationAndTree()
    {
        var binder = new Scope();
        var node = Variable(Parse("let item = input"), "item");
        var active = Make<LocalSymbol>(SymbolKind.Local, "item");
        Set(active, "get_Type", binder.Item);
        Set(active, "get_DeclaringSyntaxReferences", ImmutableArray.Create(node.GetReference()));
        binder.Active = active;
        Assert.Null(binder.TryDeclareLocalSymbolShallow(Variable(Parse("let item = input"), "item")));
        Assert.Same(active, binder.TryDeclareLocalSymbolShallow(node));
        Assert.Same(active, binder.Current);
        Assert.Equal(1, binder.Version);
    }

    [Fact]
    public void DiscardNeverEntersLookup()
    {
        var binder = new Scope();
        var node = Variable(Parse("let _ = Read()"), "_");
        Assert.Null(binder.TryDeclareLocalSymbolShallow(node));
        Assert.Empty(binder.Events);
        Assert.Equal(0, binder.Version);
    }

    private static NamedTypeSymbol CompleteType()
    {
        var type = Named("Core", "Item");
        Set(type, "get_Arity", 0);
        return type;
    }

    [Theory]
    [InlineData("var a = 1, b = 2", false, "a,b")]
    [InlineData("use stream = Open()", true, "stream")]
    public void DeclarationGroupsBindInSourceOrder(string source, bool isUse, string names)
    {
        var scope = new Scope();
        var group = Assert.IsType<BoundLocalDeclarationStatement>(scope.BindGroup(Parse(source)));
        Assert.Equal(isUse, group.IsUsing);
        Assert.Equal(names.Split(','), group.Declarators.Select(d => d.Local.Name));
        Assert.Equal(names.Split(',').Select(name => "bind " + name), scope.Events);
    }

    [Theory]
    [InlineData("let _ = Read()", "discard")]
    [InlineData("val _ = Read()", "discard")]
    [InlineData("use _ = Open()", "dispose discard")]
    [InlineData("var _ = Read()", "bind _")]
    public void DiscardDispatchDependsOnDeclarationKind(string source, string expected)
    {
        var scope = new Scope();
        scope.BindGroup(Parse(source));
        Assert.Equal(expected, Assert.Single(scope.Events));
    }

    [Fact]
    public void SeedingAConstantRequestsInitializerEvaluation()
    {
        var scope = new Scope();
        scope.SeedVariable(Variable(Parse("const item: int = 42"), "item"));
        Assert.Equal("bind item", Assert.Single(scope.Events));
        Assert.True(scope.Current.IsConst);
        Assert.Equal(42, scope.Current.ConstantValue);
    }

    [Fact]
    public void FullBindingUpgradesPlaceholderAndDeclarationQueriesKeepIdentity()
    {
        var scope = new Scope();
        var syntax = Variable(Parse("let item = Read()"), "item");
        var placeholder = scope.TryDeclareLocalSymbolShallow(syntax, allowInitializerBinding: false);
        var bound = scope.BindLocal(syntax);
        Assert.NotSame(placeholder, bound.Local);
        Assert.Same(scope.Item, bound.Type);
        Assert.Same(scope.Item, bound.Initializer!.Type);
        Assert.Same(bound.Local, scope.Current);
        Assert.Same(bound.Local, scope.BindLocal(syntax, declarationOnly: true).Local);
        Assert.Equal("bind item", Assert.Single(scope.Events));
        Assert.Equal(2, scope.Version);
        Assert.Empty(scope.Diagnostics.AsEnumerable());
    }

    [Fact]
    public void GenericFunctionAliasRetainsItsTargetAndIdentifierReference()
    {
        var scope = new Scope { Method = Make<MethodSymbol>(SymbolKind.Method, "Identity") };
        var syntax = Variable(Parse("let item = Read()"), "item");
        var alias = Assert.IsType<SourceFunctionValueSymbol>(scope.BindLocal(syntax).Local);
        Assert.Same(scope.Method, alias.TargetMethod);
        Assert.Equal(syntax.Identifier.Span, Assert.Single(alias.DeclaringSyntaxReferences).Span);
        Assert.Same(alias, scope.BindLocal(syntax, declarationOnly: true).Local);
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void DuplicateIsReportedEvenWhenTheFirstDeclarationIsOnlyRecorded(bool active)
    {
        var scope = new Scope();
        var nodes = Parse("let item = 1\nlet item = 2").DescendantNodes().OfType<VariableDeclaratorSyntax>().ToArray();
        if (active)
            scope.BindLocal(nodes[0]);
        else
            scope.Record(nodes[0], scope.Item);

        scope.BindLocal(nodes[1]);
        var diagnostic = Assert.Single(scope.Diagnostics.AsEnumerable());
        Assert.Equal("RAV0167", diagnostic.Id);
        Assert.Equal(nodes[1].Identifier.Span, diagnostic.Location.SourceSpan);
    }

    [Fact]
    public void OuterDeclarationProducesShadowingDiagnostic()
    {
        var outer = new Scope();
        var scope = new Scope { Active = outer.BindLocal(Variable(Parse("let item = 1"), "item")).Local };
        scope.BindLocal(Variable(Parse("let item = 2"), "item"));
        Assert.Equal("RAV0168", Assert.Single(scope.Diagnostics.AsEnumerable()).Id);
    }

    [Fact]
    public void OnlyDisposableDeclarationsAreTracked()
    {
        var scope = new Scope();
        scope.BindLocal(Variable(Parse("let other = Read()"), "other"));
        var resource = scope.BindLocal(Variable(Parse("use item = Open()"), "item"));
        Assert.Same(resource.Local, Assert.Single(scope.Disposals));
    }

    private static CompilationUnitSyntax Parse(string source)
    {
        var tree = SyntaxTree.ParseText(source);
        Assert.Empty(tree.GetDiagnostics());
        return tree.GetRoot();
    }

    private static VariableDeclaratorSyntax Variable(SyntaxNode root, string name)
        => root.DescendantNodes().OfType<VariableDeclaratorSyntax>().Single(node => node.Identifier.ValueText == name);

    private sealed class Scope : DeclarationBinder
    {
        public Scope() : base(Make<MethodSymbol>(SymbolKind.Method, "Read"), null)
        {
            BindingRuntime = Make<ScopeRuntime>(SymbolKind.Assembly, "Compilation");
            Set(BindingRuntime, "get_ErrorTypeSymbol", Error);
            Set(BindingRuntime, "get_AllowNullableValueTypes", true);
            Set(BindingRuntime, "GetSpecialType", Item);
            Set(BindingRuntime, "NormalizeResolvedTypeForTarget", (Func<object?[]?, object?>)(args =>
                ((TypeSymbol)args![0]!, (NamedTypeSymbol?)args[1])));
        }

        protected override ScopeRuntime BindingRuntime { get; }
        public NamedTypeSymbol Item { get; } = CompleteType();
        public ErrorTypeSymbol Error { get; } = Make<ErrorTypeSymbol>(SymbolKind.Type, "Error", TypeKind.Error);
        public TypeInfo? Available { get; set; }
        public LocalSymbol? Active { get; set; }
        public MethodSymbol? Method { get; init; }
        public LocalSymbol Current => _locals["item"].Item1;
        public int Version => _declarationState.Version;

        protected override IEnumerable<Symbol> LookupLocalDeclarationSymbols(string name, bool includeTypeFields)
            => Active is null ? [] : [Active];

        public override IEnumerable<Symbol> LookupSymbols(string name)
        {
            Events.Add("lookup " + name);
            return Method is null ? [] : [Method];
        }

        protected override TypeInfo? GetAvailableInitializerInfo(ExpressionSyntax initializer)
        {
            Events.Add("available");
            return Available;
        }

        protected override IDisposable EnterInitializerQuery() => Diagnostics.CreateNonReportingScope();

        public override BoundExpression BindExpression(ExpressionSyntax expression)
        {
            Assert.True(Diagnostics.IsReportingDisabled);
            Events.Add("bind");
            return new BoundTypeExpression(Item);
        }

        protected override TypeSymbol ValidateLocalType(TypeSymbol type, Location location)
        {
            Events.Add("validate");
            return type;
        }


        public List<string> Events { get; } = [];
        public int TrackedParents => _statementDeclarationProgress.Count;
        public void Seed(SyntaxNode node) => EnsurePrecedingStatementDeclarations(node);
        public static bool CanUpgrade(TypeSymbol current, TypeSymbol replacement)
            => ShouldUpgradeLocalDeclarationType(current, replacement);

        public void Record(VariableDeclaratorSyntax syntax, TypeSymbol type)
        {
            var local = Make<LocalSymbol>(SymbolKind.Local, syntax.Identifier.ValueText);
            Set(local, "get_Type", type);
            Set(local, "get_DeclaringSyntaxReferences", ImmutableArray.Create(new SyntaxReference(syntax.SyntaxTree!, syntax.Identifier.Span)));
            _declarationState.AddDeclaredLocal(local, syntax);
        }

        public BoundStatement BindGroup(SyntaxNode root)
        {
            var declaration = root.DescendantNodes().OfType<VariableDeclarationSyntax>().Single();
            return declaration.Parent is UseDeclarationStatementSyntax
                ? BindUseDeclarationCore(declaration)
                : BindLocalDeclarationStatement((LocalDeclarationStatementSyntax)declaration.Parent!);
        }

        public void SeedVariable(VariableDeclaratorSyntax node) => base.DeclareVariable(node, precedingReady: true);

        public IEnumerable<LocalSymbol> Disposals => _localsToDispose.Select(entry => entry.Item1);

        public BoundVariableDeclarator BindLocal(VariableDeclaratorSyntax node, bool declarationOnly = false)
            => BindLocalDeclaration(node, declarationOnly);

        protected override LocalInitializerBinding BindLocalInitializer(VariableDeclaratorSyntax variableDeclarator, VariableDeclarationSyntax decl)
        {
            Events.Add("bind " + variableDeclarator.Identifier.ValueText);
            return new LocalInitializerBinding(Item, new BoundTypeExpression(Item),
                decl.BindingKeyword.Kind == SyntaxKind.ConstKeyword ? 42 : null,
                Method, null, null, decl.Parent is UseDeclarationStatementSyntax);
        }

        protected override BoundStatement BindDiscardDeclarator(VariableDeclaratorSyntax variableDeclarator, bool isUseDeclaration)
        {
            Events.Add(isUseDeclaration ? "dispose discard" : "discard");
            return new BoundExpressionStatement(new BoundTypeExpression(Item));
        }

        protected override void DeclareVariable(VariableDeclaratorSyntax declarator, bool precedingReady)
        {
            Assert.True(Monitor.IsEntered(_executionGate));
            Events.Add((precedingReady ? "seed " : "standalone ") + declarator.Identifier.ValueText);
        }

        protected override void BindInferredLocals(LocalDeclarationStatementSyntax statement)
            => Events.Add("infer " + statement.Declaration.Declarators[0].Identifier.ValueText);

        protected override void DeclarePattern(PatternDeclarationAssignmentStatementSyntax statement) => Events.Add("pattern");
        protected override void DeclareLocalType(TypeDeclarationStatementSyntax statement) => Events.Add("type");

        public override BoundFunctionStatement BindFunction(FunctionStatementSyntax function)
        {
            var name = function.Identifier.ValueText;
            Events.Add("function " + name);
            return new BoundFunctionStatement(Make<MethodSymbol>(SymbolKind.Method, name));
        }
    }
}
