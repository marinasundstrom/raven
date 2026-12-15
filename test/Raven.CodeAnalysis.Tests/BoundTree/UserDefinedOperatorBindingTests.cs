using System.Collections.Immutable;

using Raven.CodeAnalysis.Symbols;
using Raven.CodeAnalysis.Syntax;

using static Raven.CodeAnalysis.Tests.Symbols.MetadataSymbolFixture;

namespace Raven.CodeAnalysis.Tests.BoundTree;

[Trait("Target", "Shared")]
public sealed class UserDefinedOperatorBindingTests
{
    [Theory]
    [InlineData(true, "op_UnaryNegation")]
    [InlineData(false, "op_Addition")]
    public void CheckedLookupRetriesOrdinaryOnlyWhenInapplicable(bool unary, string name)
    {
        var host = new Services();
        var ordinary = host.Add(name);
        var preferred = host.Add("op_Checked" + name[3..]);
        var left = new BoundDefaultValueExpression(host.Number);
        var right = unary ? null : left;
        var kind = unary ? SyntaxKind.MinusToken : SyntaxKind.PlusToken;
        var syntax = SyntaxTree.ParseText("let x = checked(1)").GetRoot().DescendantNodes().OfType<LiteralExpressionSyntax>().Single();
        host.Results.Enqueue(new OverloadResolutionResult(null));
        host.Results.Enqueue(new OverloadResolutionResult(ordinary));

        var result = UserDefinedOperatorBinding.Bind(host, kind, left, right, null, syntax, null, null);
        var invocation = Assert.IsType<BoundInvocationExpression>(result);
        Assert.Same(ordinary, invocation.Method);
        Assert.Equal(unary ? 1 : 2, invocation.Arguments.Count());
        Assert.Collection(host.Attempts, m => Assert.Same(preferred, m), m => Assert.Same(ordinary, m));
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void CheckedSuccessOrAmbiguityStopsLookup(bool ambiguous)
    {
        var host = new Services();
        var ordinary = host.Add("op_UnaryNegation");
        var preferred = host.Add("op_CheckedUnaryNegation");
        var syntax = SyntaxTree.ParseText("let x = checked(1)").GetRoot().DescendantNodes().OfType<LiteralExpressionSyntax>().Single();
        host.Results.Enqueue(ambiguous ? OverloadResolutionResult.Ambiguous([preferred, ordinary]) : new OverloadResolutionResult(preferred));

        var result = UserDefinedOperatorBinding.Bind(host, SyntaxKind.MinusToken, new BoundDefaultValueExpression(host.Number),
            null, Location.None, null, null, syntax);
        if (ambiguous)
            Assert.IsType<BoundErrorExpression>(result);
        else
            Assert.Same(preferred, Assert.IsType<BoundInvocationExpression>(result).Method);
        Assert.Same(preferred, Assert.Single(host.Attempts));
    }

    [Theory]
    [InlineData(true, true)]
    [InlineData(true, false)]
    [InlineData(false, true)]
    public void LiftedEqualityUsesCapturedOperandsForBothTestsAndInvocation(bool liftLeft, bool liftRight)
    {
        var host = new Services();
        var nullable = new NullableTypeSymbol(host.Number, null, null, null, []);
        var left = new BoundDefaultValueExpression(liftLeft ? nullable : host.Number);
        var right = new BoundDefaultValueExpression(liftRight ? nullable : host.Number);
        host.Results.Enqueue(new OverloadResolutionResult(host.Add("op_Equality")));

        var result = UserDefinedOperatorBinding.Bind(host, SyntaxKind.EqualsEqualsToken, left, right, null, null, null, null);
        var block = Assert.IsType<BoundBlockExpression>(result);
        var captures = block.Statements.OfType<BoundLocalDeclarationStatement>().SelectMany(s => s.Declarators).ToArray();
        Assert.Collection(captures, a => Assert.Same(left, a.Initializer), b => Assert.Same(right, b.Initializer));
        Assert.Collection(host.Converted, a => Check(a, captures[0].Local, liftLeft), b => Check(b, captures[1].Local, liftRight));

        void Check(BoundExpression operand, LocalSymbol local, bool lifted)
        {
            var access = lifted ? Assert.IsType<BoundNullableValueExpression>(operand).Operand : operand;
            Assert.Same(local, Assert.IsType<BoundLocalAccess>(access).Local);
            Assert.Equal(lifted, host.Tested.Any(t => ReferenceEquals(t, access)));
        }
    }

    private sealed class Services : UserDefinedOperatorServices
    {
        internal SourceNamedTypeSymbol Number { get; } = new("Number", null, TypeKind.Struct,
            Make<Symbol>(SymbolKind.Namespace, "Root"), null, null, [], []);
        private readonly TypeSymbol _boolean = Make<NamedTypeSymbol>(SymbolKind.Type, "Boolean", TypeKind.Struct);
        internal Queue<OverloadResolutionResult> Results { get; } = new();
        internal List<MethodSymbol> Attempts { get; } = [];
        internal List<BoundExpression> Tested { get; } = [];
        internal BoundExpression[] Converted { get; private set; } = [];
        public TypeSymbol ErrorType => throw new InvalidOperationException();
        public TypeSymbol UnitType { get; } = Make<TypeSymbol>(SymbolKind.Type, "Unit", TypeKind.Struct);

        public Services() => Set(_boolean, "get_IsValueType", true);

        internal MethodSymbol Add(string name)
        {
            var method = new SourceMethodSymbol(name, name == "op_Equality" ? _boolean : Number, [], Number, Number,
                null, [], [], methodKind: MethodKind.UserDefinedOperator);
            Number.AddMember(method);
            return method;
        }

        public IEnumerable<MethodSymbol> Constrained(string name, TypeParameterSymbol operand) => throw new InvalidOperationException();
        public IEnumerable<MethodSymbol> Extensions(string name, TypeSymbol operand) => [];
        public ImmutableArray<MethodSymbol> Accessible(ImmutableArray<MethodSymbol> methods, Location? location) => methods;

        public OverloadResolutionResult Resolve(ImmutableArray<MethodSymbol> methods, BoundArgument[] arguments, SyntaxNode? syntax)
        {
            Attempts.Add(Assert.Single(methods));
            return Results.Dequeue();
        }

        public BoundExpression Ambiguous(SyntaxKind kind, ImmutableArray<MethodSymbol> candidates, Location? location)
        {
            Assert.Equal(2, candidates.Length);
            Assert.Same(Location.None, location);
            return new BoundErrorExpression(Number);
        }

        public BoundExpression[] Convert(MethodSymbol method, BoundArgument[] arguments, SyntaxNode? syntax, Location? location) =>
            Converted = arguments.Select(a => a.Expression).ToArray();

        public LocalSymbol Temporary(string name, TypeSymbol type, SyntaxNode? syntax)
        {
            var local = Make<LocalSymbol>(SymbolKind.Local, name);
            Set(local, "get_Type", type);
            return local;
        }

        public BoundExpression HasValue(BoundExpression value)
        {
            Tested.Add(value);
            return Boolean(true);
        }

        public BoundLiteralExpression Boolean(bool value) =>
            new(value ? BoundLiteralExpressionKind.TrueLiteral : BoundLiteralExpressionKind.FalseLiteral, value, _boolean);
    }
}
