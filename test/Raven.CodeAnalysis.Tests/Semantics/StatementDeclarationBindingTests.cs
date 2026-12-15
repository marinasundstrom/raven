using System.Collections.Immutable;
using System.Threading;

using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

using DeclarationBinder = Raven.CodeAnalysis.BlockDeclarationBinder;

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

    private static NamedTypeSymbol CompleteType()
    {
        var type = Named("Core", "Item");
        Set(type, "get_Arity", 0);
        return type;
    }

    private static CompilationUnitSyntax Parse(string source)
    {
        var tree = SyntaxTree.ParseText(source);
        Assert.Empty(tree.GetDiagnostics());
        return tree.GetRoot();
    }

    private static VariableDeclaratorSyntax Variable(SyntaxNode root, string name)
        => root.DescendantNodes().OfType<VariableDeclaratorSyntax>().Single(node => node.Identifier.ValueText == name);

    private sealed class Scope() : DeclarationBinder(null)
    {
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
