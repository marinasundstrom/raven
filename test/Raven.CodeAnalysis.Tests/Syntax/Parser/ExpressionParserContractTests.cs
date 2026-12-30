using Raven.CodeAnalysis.Syntax.InternalSyntax.Parser;

namespace Raven.CodeAnalysis.Syntax.Parser.Tests;

[Trait("Target", "Shared")]
public sealed class ExpressionParserContractTests
{
    [Fact]
    public void LambdaMergesLeadingAndInlineParameterAttributesInSourceOrder()
    {
        var parser = Parser("[First]([Second] value: string) => value");
        var lambda = Assert.IsType<ParenthesizedFunctionExpressionSyntax>(parser.ParseExpression().CreateRed());
        Assert.Empty(parser.Diagnostics);
        var parameter = Assert.Single(lambda.ParameterList.Parameters);
        Assert.Equal(new[] { "First", "Second" }, parameter.AttributeLists.Select(list =>
            Assert.IsType<IdentifierNameSyntax>(Assert.Single(list.Attributes).Name).Identifier.Text));
    }

    [Theory]
    [InlineData("(value) == other")]
    [InlineData("((.B)) != Value.A")]
    [InlineData("((.A)) == Value.B")]
    public void ParenthesizedEqualityOperandDoesNotBecomeACast(string source)
    {
        var parser = Parser(source);
        var result = Assert.IsAssignableFrom<InfixOperatorExpressionSyntax>(parser.ParseExpression().CreateRed());
        Assert.IsType<ParenthesizedExpressionSyntax>(result.Left);
        Assert.Empty(result.DescendantNodes().OfType<CastExpressionSyntax>());
        Assert.Empty(parser.Diagnostics);
        Assert.Equal(source, result.ToFullString());
    }

    [Theory]
    [InlineData("\nconst Next = 1", SyntaxKind.ConstKeyword)]
    [InlineData("\nlet next = 1", SyntaxKind.LetKeyword)]
    [InlineData("\nNext()", SyntaxKind.IdentifierToken)]
    [InlineData(" }", SyntaxKind.CloseBraceToken)]
    [InlineData("]", SyntaxKind.CloseBracketToken)]
    public void ParenthesizedNameLeavesTheNextStatementOrClosingDelimiter(string after, SyntaxKind expected)
    {
        var parser = Parser("(value)" + after);
        var result = parser.ParseExpression().CreateRed();
        Assert.IsType<ParenthesizedExpressionSyntax>(result);
        Assert.Empty(parser.Diagnostics);
        Assert.Equal(expected, parser.PeekToken().Kind);
    }

    [Theory]
    [InlineData("value", SyntaxKind.IdentifierName)]
    [InlineData("42", SyntaxKind.NumericLiteralExpression)]
    [InlineData("true", SyntaxKind.TrueLiteralExpression)]
    [InlineData("null", SyntaxKind.NullLiteralExpression)]
    [InlineData("'a'", SyntaxKind.CharacterLiteralExpression)]
    [InlineData("\"text\"", SyntaxKind.StringLiteralExpression)]
    [InlineData("\"hello $name\"", SyntaxKind.InterpolatedStringExpression)]
    [InlineData("self", SyntaxKind.SelfExpression)]
    [InlineData("base", SyntaxKind.BaseExpression)]
    [InlineData("a + b * c", SyntaxKind.AddExpression)]
    [InlineData("a ?? b", SyntaxKind.NullCoalesceExpression)]
    [InlineData("a && b || c", SyntaxKind.LogicalOrExpression)]
    [InlineData("value is int", SyntaxKind.IsPatternExpression)]
    [InlineData("value as string", SyntaxKind.AsExpression)]
    [InlineData("value = 1", SyntaxKind.SimpleAssignmentExpression)]
    [InlineData("-value", SyntaxKind.UnaryMinusExpression)]
    [InlineData("!value", SyntaxKind.LogicalNotExpression)]
    [InlineData("(value)", SyntaxKind.ParenthesizedExpression)]
    [InlineData("(int)value", SyntaxKind.CastExpression)]
    [InlineData("(1, 2)", SyntaxKind.TupleExpression)]
    [InlineData("()", SyntaxKind.UnitExpression)]
    [InlineData("F(1, name: 2)", SyntaxKind.InvocationExpression)]
    [InlineData("value.Member", SyntaxKind.SimpleMemberAccessExpression)]
    [InlineData("value[0]", SyntaxKind.ElementAccessExpression)]
    [InlineData("[1, 2]", SyntaxKind.CollectionExpression)]
    [InlineData("[|1, 2|]", SyntaxKind.ArrayExpression)]
    [InlineData("default(int)", SyntaxKind.DefaultExpression)]
    [InlineData("typeof(int)", SyntaxKind.TypeOfExpression)]
    [InlineData("sizeof(int)", SyntaxKind.SizeOfExpression)]
    [InlineData("nameof(value.Member)", SyntaxKind.NameOfExpression)]
    [InlineData("if ready then 1 else 2", SyntaxKind.IfExpression)]
    [InlineData("match value { 1 => 2; _ => 3; }", SyntaxKind.MatchExpression)]
    [InlineData("value match { 1 => 2; _ => 3; }", SyntaxKind.PostfixMatchExpression)]
    [InlineData("x => x", SyntaxKind.SimpleFunctionExpression)]
    [InlineData("(x: int) => x + 1", SyntaxKind.ParenthesizedFunctionExpression)]
    [InlineData("func F(x: int) -> int { return x }", SyntaxKind.ParenthesizedFunctionExpression)]
    [InlineData("{ val x = 1; x }", SyntaxKind.Block)]
    [InlineData("await F()", SyntaxKind.AwaitExpression)]
    [InlineData("throw failure", SyntaxKind.ThrowExpression)]
    [InlineData("return 1", SyntaxKind.ReturnExpression)]
    public void ExpressionPreservesSourceAndShape(string source, SyntaxKind kind)
    {
        var parser = Parser(source);
        var result = parser.ParseExpression().CreateRed();
        Assert.Equal(kind, result.Kind);
        Assert.Equal(source, result.ToFullString());
        Assert.Empty(parser.Diagnostics);
        Assert.Equal(SyntaxKind.EndOfFileToken, parser.PeekToken().Kind);
    }

    [Theory]
    [InlineData("(string?, int)[](3)")]
    [InlineData("(name: string?, value: int)[](3)")]
    [InlineData("((int, int), string?)[][](3)")]
    public void CompositeArrayAllocationParsesItsElementAsAType(string source)
    {
        var parser = Parser(source);
        var invocation = Assert.IsType<InvocationExpressionSyntax>(parser.ParseExpression().CreateRed());
        Assert.IsType<ArrayTypeSyntax>(invocation.Expression);
        Assert.Equal(source, invocation.ToFullString());
        Assert.Empty(parser.Diagnostics);
        Assert.Equal(SyntaxKind.EndOfFileToken, parser.PeekToken().Kind);
    }

    [Theory]
    [InlineData("F(1", SyntaxKind.CloseParenToken)]
    [InlineData("[1, 2", SyntaxKind.CloseBracketToken)]
    [InlineData("(1, 2", SyntaxKind.CloseParenToken)]
    [InlineData("[|1, 2", SyntaxKind.CloseArrayToken)]
    public void MissingClosingDelimiterPreservesInput(string source, SyntaxKind delimiter)
    {
        var parser = Parser(source);
        var result = parser.ParseExpression().CreateRed();
        Assert.Equal(source, result.ToFullString());
        Assert.Contains(result.DescendantTokens(), token => token.IsMissing && token.Kind == delimiter);
        Assert.NotEmpty(parser.Diagnostics);
    }

    [Theory]
    [InlineData("|", "let next = 1")]
    [InlineData("|", "if true { return }")]
    [InlineData("&", "if true { return }")]
    public void ParenthesizedFlagsDoNotConsumeFollowingStatement(string operation, string nextStatement)
    {
        var source = $"value & ~(Flags.A {operation} Flags.B)\n{nextStatement}";
        var parser = Parser(source);
        var result = parser.ParseExpression().CreateRed();
        Assert.Empty(parser.Diagnostics);
        Assert.Empty(result.DescendantNodes().OfType<CastExpressionSyntax>());
        Assert.Single(result.DescendantNodes().OfType<ParenthesizedExpressionSyntax>());
        Assert.Equal(nextStatement.StartsWith("let") ? SyntaxKind.LetKeyword : SyntaxKind.IfKeyword,
            parser.PeekToken().Kind);
    }

    [Theory]
    [InlineData("(A | B)value")]
    [InlineData("(A & B)value")]
    public void CompositeTypeCastRetainsItsOperand(string source)
    {
        var parser = Parser(source);
        var result = parser.ParseExpression().CreateRed();
        Assert.IsType<CastExpressionSyntax>(result);
        Assert.Equal(source, result.ToFullString());
        Assert.Empty(parser.Diagnostics);
    }

    [Theory]
    [InlineData("(self.first, self.second) = (1, 2)")]
    [InlineData("(first, items[index]) = values")]
    [InlineData("(Get().Value, (self.second, self.third)) = values")]
    public void DeconstructionLocationsPreserveSource(string source)
    {
        var parser = Parser(source);
        var assignment = Assert.IsType<AssignmentExpressionSyntax>(parser.ParseExpression().CreateRed());
        Assert.IsType<PositionalPatternSyntax>(assignment.Left);
        Assert.Equal(source, assignment.ToFullString());
        Assert.Empty(parser.Diagnostics);
        Assert.Equal(SyntaxKind.EndOfFileToken, parser.PeekToken().Kind);
    }

    [Theory]
    [InlineData("A.Item { Value: not null }")]
    [InlineData("not A.Item { Value: not null }")]
    [InlineData("A.B.Item { Value: not null }")]
    [InlineData("not A.B.Item { Value: not null }")]
    [InlineData("A.Item<int> { Value: not null }")]
    [InlineData("not A.Item<int> { Value: not null }")]
    public void QualifiedPropertyPatternInHeaderKeepsFollowingBody(string pattern)
    {
        var source = $"value is {pattern} {{ return }}";
        var parser = new ExpressionSyntaxParser(new BaseParseContext(new Lexer(new StringReader(source))), stopOnOpenBrace: true);
        var result = parser.ParseExpression().CreateRed();
        Assert.Single(result.DescendantNodes().OfType<PropertyPatternSyntax>());
        Assert.Equal($"value is {pattern}", result.ToFullString().TrimEnd());
        Assert.Empty(parser.Diagnostics);
        Assert.Equal(SyntaxKind.OpenBraceToken, parser.PeekToken().Kind);
        Assert.Equal(SyntaxKind.ReturnKeyword, parser.PeekToken(1).Kind);
    }

    [Theory]
    [InlineData("{}")]
    [InlineData("{ next }")]
    public void QualifiedTypePatternDoesNotConsumeStatementBody(string body)
    {
        var parser = new ExpressionSyntaxParser(new BaseParseContext(new Lexer(new StringReader($"value is A.Item {body}"))), stopOnOpenBrace: true);
        var result = parser.ParseExpression().CreateRed();
        Assert.Empty(result.DescendantNodes().OfType<PropertyPatternSyntax>());
        Assert.Empty(parser.Diagnostics);
        Assert.Equal(SyntaxKind.OpenBraceToken, parser.PeekToken().Kind);
    }

    private static ExpressionSyntaxParser Parser(string source) =>
        new(new BaseParseContext(new Lexer(new StringReader(source))));
}
