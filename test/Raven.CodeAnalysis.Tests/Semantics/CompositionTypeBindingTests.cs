using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Syntax.InternalSyntax.Parser;

using static Raven.CodeAnalysis.Binder;
using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

using Services = Raven.CodeAnalysis.CompositionTypeServices;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public sealed class CompositionTypeBindingTests
{
    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void UnionPreservesOrderAndUsesOnlyTheSelectedFactory(bool structural)
    {
        var state = new State();
        var result = BindUnion(Parse<UnionTypeSyntax>("A | B | C"), new Context(state, structural));
        Assert.Same(state.Output, result.ResolvedType);
        Assert.Equal(structural ? "structural" : "carrier", state.Factory);
        Assert.Equal(new[] { "A", "B", "C" }, state.Types.Select(t => t.Name));
    }

    [Fact]
    public void UnionPreservesNestedFailuresAndSkipsConstruction()
    {
        var state = new State();
        var result = BindUnion(Parse<UnionTypeSyntax>("BadA | B | BadC"), new Context(state));
        Assert.Same(state.Error, result.ResolvedType);
        Assert.Null(state.Factory);
        Assert.Equal(new[] { "BadA", "B", "BadC" }, state.Visited);
        Assert.Equal(new[]
        {
            TypeResolutionFailureKind.UnionElementFailed, TypeResolutionFailureKind.TypeNotFound,
            TypeResolutionFailureKind.UnionElementFailed, TypeResolutionFailureKind.TypeNotFound
        }, result.FailureKinds);
        Assert.Equal(result.FailureKinds, result.Issues.Select(i => i.Kind));
        Assert.Equal(new[] { "BadA", "BadA", "BadC", "BadC" }, result.Issues.Select(i => i.Syntax.ToString()));
    }

    [Fact]
    public void MissingCarrierFailsAtTheUnion()
    {
        var state = new State { MissingCarrier = true };
        var syntax = Parse<UnionTypeSyntax>("A | B");
        var result = BindUnion(syntax, new Context(state));
        Assert.Equal(TypeResolutionFailureKind.FrameworkTypeNotFound, Assert.Single(result.FailureKinds));
        Assert.Same(syntax, Assert.Single(result.Issues).Syntax);
    }

    [Fact]
    public void StructuralUnionRejectsUnboundAlternative()
    {
        var state = new State();
        var result = BindUnion(Parse<UnionTypeSyntax>("Open | B"), new Context(state, true));
        Assert.Equal(TypeResolutionFailureKind.UnionElementFailed, Assert.Single(result.FailureKinds));
        Assert.Null(state.Factory);
    }

    [Fact]
    public void ConstraintOnlyPolicyAcceptsNestedConjunctions()
    {
        var tree = SyntaxTree.ParseText("class Box<T> where T: (A & (B & C)) {}");
        var syntax = tree.GetRoot().DescendantNodes().OfType<IntersectionTypeSyntax>().Last();
        var state = new State();
        var result = BindIntersectionConstraint(syntax, new Context(state));
        Assert.Same(state.Output, result.ResolvedType);
        Assert.Equal("intersection", state.Factory);
        Assert.Equal(new[] { "B", "C" }, state.Types.Select(t => t.Name));
    }

    [Fact]
    public void ConstraintOnlyPolicyRejectsStandaloneIntersectionBeforeResolution()
    {
        var state = new State();
        var result = BindIntersectionConstraint(Parse<IntersectionTypeSyntax>("A & B"), new Context(state));
        Assert.Equal(TypeResolutionFailureKind.IntersectionTypeNotSupported, Assert.Single(result.FailureKinds));
        Assert.Empty(state.Visited);
    }

    [Fact]
    public void StructuralIntersectionAcceptsAnOpenClassAndInterface()
    {
        var state = new State();
        var result = BindIntersectionConstraint(Parse<IntersectionTypeSyntax>("Base & A"), new Context(state, true));
        Assert.Same(state.Output, result.ResolvedType);
        Assert.Equal(new[] { "Base", "A" }, state.Types.Select(t => t.Name));
    }

    [Theory]
    [InlineData("Closed", (int)TypeResolutionFailureKind.IntersectionTypeNotSupported)]
    [InlineData("Bad", (int)TypeResolutionFailureKind.TypeNotFound)]
    public void IntersectionStopsAtFirstFailure(string first, int expected)
    {
        var state = new State();
        var result = BindIntersectionConstraint(Parse<IntersectionTypeSyntax>($"{first} & A"), new Context(state, true));
        Assert.Equal((TypeResolutionFailureKind)expected, Assert.Single(result.FailureKinds));
        Assert.Equal(first, Assert.Single(state.Visited));
        Assert.Null(state.Factory);
    }

    private static T Parse<T>(string text) where T : TypeSyntax
    {
        var parser = new NameSyntaxParser(new BaseParseContext(new Lexer(new StringReader(text))));
        var syntax = parser.ParseTypeName().CreateRed();
        Assert.Empty(parser.Diagnostics);
        return Assert.IsAssignableFrom<T>(syntax);
    }

    private sealed class State
    {
        internal readonly TypeSymbol Output = Named("Library", "Signature");
        internal readonly TypeSymbol Error = Make<TypeSymbol>(SymbolKind.Type, "Error", TypeKind.Error);
        internal readonly List<string> Visited = [];
        internal TypeSymbol[] Types = [];
        internal string? Factory;
        internal bool MissingCarrier;
    }

    private readonly struct Context(State state, bool structural = false) : Services
    {
        public bool SupportsIntersectionTypes => structural;
        public bool UsesStructuralCompositions => structural;
        public TypeSymbol ErrorTypeSymbol => state.Error;

        public ResolveTypeResult Resolve(TypeSyntax syntax)
        {
            var name = syntax.ToString();
            state.Visited.Add(name);
            if (name.StartsWith("Bad", StringComparison.Ordinal))
            {
                return new ResolveTypeResult
                {
                    ResolvedType = state.Error,
                    Failed = true,
                    FailureKinds = [TypeResolutionFailureKind.TypeNotFound],
                    Issues = [ResolveTypeResult.ResolutionIssue.Failure(syntax, TypeResolutionFailureKind.TypeNotFound)]
                };
            }

            var kind = name is "Base" or "Closed" ? TypeKind.Class : TypeKind.Interface;
            var type = Make<NamedTypeSymbol>(SymbolKind.Type, name, kind);
            Set(type, "get_IsUnboundGenericType", name == "Open");
            Set(type, "get_IsReferenceType", true);
            Set(type, "get_IsClosed", name == "Closed");
            return new ResolveTypeResult { ResolvedType = type };
        }

        public TypeSymbol CreateIntersection(TypeSymbol[] types) => Create("intersection", types);
        public TypeSymbol CreateStructuralUnion(TypeSymbol[] types) => Create("structural", types);
        public TypeSymbol? CreateCarrierUnion(TypeSymbol[] types) => state.MissingCarrier ? null : Create("carrier", types);

        private TypeSymbol Create(string factory, TypeSymbol[] types)
        {
            Assert.Null(state.Factory);
            state.Factory = factory;
            state.Types = types;
            return state.Output;
        }
    }
}
