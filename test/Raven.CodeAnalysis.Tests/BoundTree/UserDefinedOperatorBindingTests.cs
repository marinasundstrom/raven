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

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void ConditionPrefersImplicitConversionBeforeTruthOperator(bool implicitConversion)
    {
        var host = new Services { ImplicitBoolean = implicitConversion };
        var truth = host.Add("op_True");
        host.Results.Enqueue(new OverloadResolutionResult(truth));
        var syntax = SyntaxTree.ParseText("let x = 1").GetRoot().DescendantNodes().OfType<LiteralExpressionSyntax>().Single();
        var value = new BoundDefaultValueExpression(host.Number);

        var result = TruthOperatorBinding.Condition(host, value, syntax);
        if (implicitConversion)
        {
            Assert.Empty(host.Attempts);
            Assert.IsType<BoundLiteralExpression>(result);
        }
        else
        {
            var invocation = Assert.IsType<BoundInvocationExpression>(result);
            Assert.Same(truth, invocation.Method);
            Assert.Same(value, Assert.Single(invocation.Arguments));
        }
    }

    [Theory]
    [InlineData(SyntaxKind.AmpersandAmpersandToken, "op_BitwiseAnd", "op_False")]
    [InlineData(SyntaxKind.AndToken, "op_BitwiseAnd", "op_False")]
    [InlineData(SyntaxKind.BarBarToken, "op_BitwiseOr", "op_True")]
    [InlineData(SyntaxKind.OrToken, "op_BitwiseOr", "op_True")]
    public void LogicalOperatorTestsCapturedLeftAndKeepsRightConditional(SyntaxKind kind, string combine, string test)
    {
        var host = new Services();
        foreach (var name in new[] { combine, "op_True", "op_False" })
            host.Results.Enqueue(new OverloadResolutionResult(host.Add(name)));

        var left = new BoundDefaultValueExpression(host.Number);
        var right = new BoundDefaultValueExpression(host.Number);
        var result = TruthOperatorBinding.Logical(host, kind, left, right, null, null, null, null);
        var statements = Assert.IsType<BoundBlockExpression>(result).Statements.ToArray();
        var capture = Assert.Single(Assert.IsType<BoundLocalDeclarationStatement>(statements[0]).Declarators);
        Assert.Same(left, capture.Initializer);
        var branch = Assert.IsType<BoundIfExpression>(Assert.IsType<BoundExpressionStatement>(statements[1]).Expression);
        var access = Assert.IsType<BoundLocalAccess>(branch.ThenBranch);
        Assert.Same(capture.Local, access.Local);
        var truth = Assert.IsType<BoundInvocationExpression>(branch.Condition);
        Assert.Equal(test, truth.Method.Name);
        Assert.Same(access, Assert.Single(truth.Arguments));
        var call = Assert.IsType<BoundInvocationExpression>(branch.ElseBranch);
        Assert.Equal(combine, call.Method.Name);
        Assert.Collection(call.Arguments, a => Assert.Same(access, a), b => Assert.Same(right, b));
    }

    [Theory]
    [InlineData(true)]
    [InlineData(false)]
    public void MissingTruthPairRejectsLogicalOperator(bool hasTrue)
    {
        var host = new Services();
        host.Results.Enqueue(new OverloadResolutionResult(host.Add("op_BitwiseAnd")));
        if (hasTrue)
            host.Results.Enqueue(new OverloadResolutionResult(host.Add("op_True")));
        else
            host.Add("op_False");
        var value = new BoundDefaultValueExpression(host.Number);
        var result = TruthOperatorBinding.Logical(host, SyntaxKind.AndToken, value, value, null, null, null, null);
        Assert.IsType<BoundErrorExpression>(result);
    }

    private sealed class Services : TruthOperatorServices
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

        public Services()
        {
            Set(_boolean, "get_IsValueType", true);
            Set(_boolean, "get_SpecialType", SpecialType.System_Boolean);
        }

        public TypeSymbol BooleanType => _boolean;
        internal bool ImplicitBoolean { get; init; }

        public Conversion Classify(TypeSymbol source, TypeSymbol target) => new(isImplicit: ImplicitBoolean);

        public BoundExpression Apply(BoundExpression value, TypeSymbol target, Conversion conversion, SyntaxNode syntax) =>
            Boolean(true);

        public BoundExpression InvalidCondition(TypeSymbol source, TypeSymbol target, Location location) => new BoundErrorExpression(Number);

        public BoundExpression InvalidLogical(SyntaxKind kind, BoundExpression left, BoundExpression right, Location? location) =>
            new BoundErrorExpression(Number);

        internal MethodSymbol Add(string name)
        {
            var method = new SourceMethodSymbol(name, name is "op_Equality" or "op_True" or "op_False" ? _boolean : Number, [], Number, Number,
                null, [], [], methodKind: MethodKind.UserDefinedOperator);
            if (name is "op_BitwiseAnd" or "op_BitwiseOr")
                method.SetParameters([
                    new SourceParameterSymbol("left", Number, method, Number, null, [], []),
                    new SourceParameterSymbol("right", Number, method, Number, null, [], [])
                ]);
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
