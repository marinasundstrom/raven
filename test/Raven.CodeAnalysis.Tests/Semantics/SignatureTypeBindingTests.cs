using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Syntax.InternalSyntax.Parser;

using static Raven.CodeAnalysis.Binder;
using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

using Services = Raven.CodeAnalysis.SignatureTypeServices;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public sealed class SignatureTypeBindingTests
{
    [Fact]
    public void TupleUsesLogicalLabelsAndKeepsUnnamedElementsInPlace()
    {
        var state = new State();
        var result = BindTuple(Parse<TupleTypeSyntax>("(`first name`: A, B, last: C)"), new Context(state));

        Assert.True(result.Success);
        Assert.Same(state.Output, result.ResolvedType);
        Assert.Equal(new[] { "A", "B", "C" }, state.Visited);
        Assert.Collection(state.Elements,
            first => { Assert.Equal("first name", first.name); Assert.Same(state.Types["A"], first.type); },
            second => { Assert.Null(second.name); Assert.Same(state.Types["B"], second.type); },
            last => { Assert.Equal("last", last.name); Assert.Same(state.Types["C"], last.type); });
    }

    [Theory]
    [InlineData("() -> R", "")]
    [InlineData("A -> R", "A")]
    [InlineData("(A, B, C) -> R", "A,B,C")]
    [InlineData("((x: A, y: B)) -> R", "((x: A, y: B))")]
    [InlineData("A -> B -> R", "A")]
    public void FunctionsResolveEachParameterAndThenTheReturnType(string source, string parameterNames)
    {
        var state = new State();
        var syntax = Parse<FunctionTypeSyntax>(source);
        var result = BindFunction(syntax, new Context(state));
        Assert.True(result.Success);
        Assert.Same(state.Output, result.ResolvedType);
        Assert.Equal(parameterNames, string.Join(",", state.Parameters.Select(p => p.Name)));
        Assert.Same(state.Types[syntax.ReturnType.ToString()], state.ReturnType);
        Assert.Equal(state.Parameters.Length + 1, state.Visited.Count);
        Assert.Equal(syntax.ReturnType.ToString(), state.Visited.Last());
    }

    [Theory]
    [InlineData("(BadA, B, BadC)")]
    [InlineData("(BadA, B) -> BadC")]
    [InlineData("BadA -> BadC")]
    public void FailuresAccumulateInSourceOrderWithoutConstructingAPartialSignature(string source)
    {
        var state = new State();
        var context = new Context(state);
        var syntax = Parse<TypeSyntax>(source);
        var result = syntax is FunctionTypeSyntax function
            ? BindFunction(function, context)
            : BindTuple((TupleTypeSyntax)syntax, context);

        Assert.True(result.Failed);
        Assert.Same(state.Error, result.ResolvedType);
        Assert.False(state.Constructed);
        var tuple = syntax is TupleTypeSyntax;
        Assert.Equal(new[]
        {
            tuple ? TypeResolutionFailureKind.TupleElementFailed : TypeResolutionFailureKind.FunctionParameterFailed,
            TypeResolutionFailureKind.TypeNotFound,
            tuple ? TypeResolutionFailureKind.TupleElementFailed : TypeResolutionFailureKind.FunctionReturnFailed,
            TypeResolutionFailureKind.TypeNotFound
        }, result.FailureKinds);
        Assert.Equal(result.FailureKinds, result.Issues.Select(issue => issue.Kind));
        Assert.Equal(new[] { "BadA", "BadA", "BadC", "BadC" }, result.Issues.Select(issue => issue.Syntax.ToString()));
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
        internal readonly Dictionary<string, TypeSymbol> Types = new();
        internal readonly List<string> Visited = [];
        internal (string? name, TypeSymbol type)[] Elements = [];
        internal TypeSymbol[] Parameters = [];
        internal TypeSymbol? ReturnType;
        internal bool Constructed;
    }

    private readonly struct Context(State state) : Services
    {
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

            var type = Named("Library", name);
            state.Types.Add(name, type);
            return new ResolveTypeResult { ResolvedType = type };
        }

        public TypeSymbol CreateTuple((string? name, TypeSymbol type)[] elements)
        {
            state.Elements = elements;
            state.Constructed = true;
            return state.Output;
        }

        public TypeSymbol CreateFunction(TypeSymbol[] parameters, TypeSymbol returnType)
        {
            state.Parameters = parameters;
            state.ReturnType = returnType;
            state.Constructed = true;
            return state.Output;
        }
    }
}
