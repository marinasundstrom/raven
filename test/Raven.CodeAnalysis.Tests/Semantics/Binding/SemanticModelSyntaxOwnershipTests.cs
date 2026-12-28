using System.Linq;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Semantics.Tests;

public sealed class SemanticModelSyntaxOwnershipTests : CompilationTestBase
{
    [Fact, Trait("Target", "Shared")]
    public void ForLoopUsesTheActiveParentScopeAfterAnEarlierQuery()
    {
        var tree = SyntaxTree.ParseText("for value in [1, 2] { let copy = value }");
        var model = CreateCompilation(tree).GetSemanticModel(tree);
        var loop = tree.GetRoot().DescendantNodes().OfType<ForStatementSyntax>().Single();
        var original = model.GetBinder(loop);
        var active = new LocalScopeBinder(original.ParentBinder!);

        var rebound = model.GetBinder(loop, active);
        Assert.Same(active, rebound.ParentBinder);
        Assert.Same(rebound, model.GetBinder(loop, active));
        Assert.Same(rebound, model.GetBinder(loop, rebound));
    }

    [Theory]
    [Trait("Target", "Shared")]
    [InlineData("let value = match true { _ => 1 }", "matchExpression")]
    [InlineData("let value = true match { _ => 1 }", "matchExpression")]
    [InlineData("match true { _ => {} }", "matchStatement")]
    public void MatchQueriesRejectForeignSyntax(string source, string parameter)
    {
        var tree = SyntaxTree.ParseText(source);
        var foreign = SyntaxTree.ParseText(source);
        var model = CreateCompilation(tree).GetSemanticModel(tree);

        MatchExhaustivenessInfo Query(SyntaxTree input, MatchExhaustivenessOptions options = default)
        {
            var match = input.GetRoot().DescendantNodes().Single(node =>
                node is MatchExpressionSyntax or PostfixMatchExpressionSyntax or MatchStatementSyntax);
            return match switch
            {
                MatchExpressionSyntax prefix => model.GetMatchExhaustiveness(prefix, options),
                PostfixMatchExpressionSyntax postfix => model.GetMatchExhaustiveness(postfix, options),
                MatchStatementSyntax statement => model.GetMatchExhaustiveness(statement, options),
                _ => throw new InvalidOperationException()
            };
        }

        Assert.Throws<ArgumentException>(parameter, () => Query(foreign));
        Assert.True(Query(tree).IsExhaustive);
        Assert.False(Query(tree, new MatchExhaustivenessOptions(ignoreCatchAllPatterns: true)).IsExhaustive);
    }

    [Fact]
    [Trait("Target", "Shared")]
    public void NullTypeIsCanonicalWithinOneCompilation()
    {
        var tree = SyntaxTree.ParseText("let value: string? = null");
        var compilation = CreateCompilation(tree);
        compilation.EnsureSetup();
        var symbols = new TypeSymbol[16];
        System.Threading.Tasks.Parallel.For(0, symbols.Length, index => symbols[index] = compilation.NullTypeSymbol);
        Assert.All(symbols, symbol => Assert.Same(compilation.NullTypeSymbol, symbol));
        Assert.NotSame(compilation.NullTypeSymbol, CreateCompilation(tree).NullTypeSymbol);
    }

    [Theory, Trait("Target", "Shared")]
    [InlineData("41")]
    [InlineData("answer")]
    public void ConstantQueryRejectsForeignExpressionsBeforeEvaluation(string initializer)
    {
        var source = $"let value = {initializer}";
        var tree = SyntaxTree.ParseText(source);
        var model = CreateCompilation(tree).GetSemanticModel(tree);
        var foreign = SyntaxTree.ParseText(source).GetRoot()
            .DescendantNodes().OfType<VariableDeclaratorSyntax>().Single().Initializer!.Value;

        Assert.Throws<ArgumentException>("expression", () => model.GetConstantValue(foreign));
    }

    [Fact, Trait("Target", "Shared")]
    public void TryGetSymbolInfoRejectsForeignNodesBeforeLookingUpCachedSymbols()
    {
        const string source = "let value = 42\nlet copy = value";
        var tree = SyntaxTree.ParseText(source);
        var model = CreateCompilation(tree).GetSemanticModel(tree);
        var local = tree.GetRoot().DescendantNodes().OfType<IdentifierNameSyntax>().Single();
        Assert.True(model.TryGetSymbolInfo(local, out _));
        var foreign = SyntaxTree.ParseText(source).GetRoot().DescendantNodes().OfType<IdentifierNameSyntax>().Single();
        Assert.Throws<ArgumentException>("node", () => model.TryGetSymbolInfo(foreign, out _));
    }

    [Fact]
    public void AuthoritativeSemanticQueries_RejectNodesFromAnotherSyntaxTree()
    {
        var source = "let value: int = 1";
        var modelTree = SyntaxTree.ParseText(source);
        var foreignTree = SyntaxTree.ParseText(source);
        var compilation = CreateCompilation(modelTree);
        var model = compilation.GetSemanticModel(modelTree);
        var foreignRoot = foreignTree.GetRoot();
        var declarator = foreignRoot.DescendantNodes().OfType<VariableDeclaratorSyntax>().Single();
        var expression = declarator.Initializer!.Value;

        Assert.Throws<ArgumentException>(() => model.GetDeclaredSymbol(declarator));
        Assert.Throws<ArgumentException>(() => model.GetSymbolInfo(expression));
        Assert.Throws<ArgumentException>(() => model.GetTypeInfo(expression));
        Assert.Throws<ArgumentException>(() => model.GetOperation(expression));
    }

    [Theory]
    [Trait("Target", "Shared")]
    [InlineData(false)]
    [InlineData(true)]
    public void BinderLookup_RequiresScopeForDetachedExpression(bool incremental)
    {
        var tree = SyntaxTree.ParseText("let value = 1");
        var compilation = CreateCompilation(tree);
        var model = compilation.GetSemanticModel(tree);
        var detached = SyntaxFactory.IdentifierName(SyntaxFactory.Identifier("value"));

        Assert.Throws<ArgumentException>("node", () => incremental
            ? model.GetIncrementalSemanticQueryBinderForTesting(detached)
            : model.GetBinder(detached));

        var scope = model.GetBinder(tree.GetRoot());
        Assert.Same(scope, model.GetBinder(detached, scope));
    }

    [Fact]
    public void AuthoritativeSemanticQueries_RejectDetachedNodes()
    {
        var tree = SyntaxTree.ParseText("let value = 1");
        var compilation = CreateCompilation(tree);
        var model = compilation.GetSemanticModel(tree);
        var detached = SyntaxFactory.IdentifierName(SyntaxFactory.Identifier("value"));

        Assert.Throws<ArgumentException>(() => model.GetSymbolInfo(detached));
        Assert.Throws<ArgumentException>(() => model.GetTypeInfo(detached));
        Assert.Throws<ArgumentException>(() => model.GetOperation(detached));
    }

    [Fact]
    public void SpecializedSemanticQueries_RejectNodesFromAnotherSyntaxTree()
    {
        const string source = """
func Test() {
    let offset = 1
    let add = (value: int) => value + offset
}
""";
        var modelTree = SyntaxTree.ParseText(source);
        var foreignTree = SyntaxTree.ParseText(source);
        var compilation = CreateCompilation(modelTree);
        var model = compilation.GetSemanticModel(modelTree);
        var functionExpression = foreignTree.GetRoot().DescendantNodes().OfType<FunctionExpressionSyntax>().Single();
        var parameter = functionExpression.DescendantNodes().OfType<ParameterSyntax>().Single();

        Assert.Throws<ArgumentException>(() => model.GetCapturedVariables(functionExpression));
        Assert.Throws<ArgumentException>(() => model.GetFunctionExpressionParameterSymbol(parameter));
    }

    [Fact]
    public void ExpandedDeclarationQuery_RejectsAttributeFromAnotherSyntaxTree()
    {
        const string source = "[Obsolete] class C {}";
        var modelTree = SyntaxTree.ParseText(source);
        var foreignTree = SyntaxTree.ParseText(source);
        var compilation = CreateCompilation(modelTree);
        var model = compilation.GetSemanticModel(modelTree);
        var attribute = foreignTree.GetRoot().DescendantNodes().OfType<AttributeSyntax>().Single();

        Assert.Throws<ArgumentException>(() => model.GetExpandedDeclaration(attribute));
    }
}
