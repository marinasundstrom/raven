using ExpressionParserContract = Raven.CodeAnalysis.Syntax.InternalSyntax.Parser.ExpressionSyntaxParser;

using Raven.CodeAnalysis.Syntax.InternalSyntax.Parser;

namespace Raven.CodeAnalysis.Syntax.Parser.Tests;

[Trait("Target", "Shared")]
public sealed class MatchArmPredefinedTypeContractTests
{
    public static IEnumerable<object[]> Cases()
    {
        foreach (var keyword in new[] { "string", "bool", "char", "sbyte", "short", "ushort", "int", "uint", "long", "ulong", "float", "double", "decimal", "byte", "nint", "nuint", "object", "unit" })
            foreach (var keywordFirst in new[] { false, true })
                foreach (var multiline in new[] { false, true })
                    yield return new object[] { keyword, keywordFirst, multiline };
    }

    [Theory]
    [MemberData(nameof(Cases))]
    public void PredefinedTypeMemberCallRemainsTheArmExpression(string keyword, bool keywordFirst, bool multiline)
    {
        var separator = multiline ? "\n" : " ";
        var source = (keywordFirst ? "match value" : "value match") + " {" + separator +
            "0 => " + keyword + ".Parse(\"0\")," + separator + "_ => 0" + separator + "}";
        using var reader = new StringReader(source);
        var context = new BaseParseContext(new Lexer(reader), new ParseOptions());
        var parser = new ExpressionParserContract(context);
        var root = parser.ParseExpression().CreateRed();
        var arms = root is MatchExpressionSyntax first ? first.Arms : Assert.IsType<PostfixMatchExpressionSyntax>(root).Arms;
        Assert.Equal(2, arms.Count);
        var call = Assert.IsType<InvocationExpressionSyntax>(arms[0].Expression);
        var member = Assert.IsType<MemberAccessExpressionSyntax>(call.Expression);
        Assert.Equal(keyword, member.Expression.ToString());
        Assert.Equal("Parse", member.Name.Identifier.ValueText);
        Assert.IsType<DiscardPatternSyntax>(arms[1].Pattern);
        Assert.Equal(source, root.ToFullString());
        Assert.Empty(parser.Diagnostics);
        Assert.Equal(SyntaxKind.EndOfFileToken, parser.PeekToken().Kind);
    }

    [Theory]
    [InlineData("typeof(int)", SyntaxKind.TypeOfExpression)]
    [InlineData("sizeof(int)", SyntaxKind.SizeOfExpression)]
    [InlineData("nameof(value)", SyntaxKind.NameOfExpression)]
    [InlineData("default(int)", SyntaxKind.DefaultExpression)]
    public void KeywordExpressionBeforeAnotherArmIsNotMissing(string expression, SyntaxKind expected)
    {
        foreach (var header in new[] { "match value", "value match" })
        {
            var source = $"{header} {{\n    0 => {expression}\n    _ => fallback\n}}";
            using var reader = new StringReader(source);
            var context = new BaseParseContext(new Lexer(reader), new ParseOptions());
            var parser = new ExpressionParserContract(context);
            var root = parser.ParseExpression().CreateRed();
            var arms = root is MatchExpressionSyntax first ? first.Arms : Assert.IsType<PostfixMatchExpressionSyntax>(root).Arms;
            Assert.Empty(parser.Diagnostics);
            Assert.Equal(2, arms.Count);
            Assert.Equal(expected, arms[0].Expression.Kind);
            Assert.IsType<DiscardPatternSyntax>(arms[1].Pattern);
            Assert.Equal(source, root.ToFullString());
        }
    }

    [Fact]
    public void MissingExpressionStillPreservesFollowingDiscardArm()
    {
        using var reader = new StringReader("match value { 0 =>\n _ => 1 }");
        var context = new BaseParseContext(new Lexer(reader), new ParseOptions());
        var parser = new ExpressionParserContract(context);
        var root = Assert.IsType<MatchExpressionSyntax>(parser.ParseExpression().CreateRed());
        Assert.Equal(2, root.Arms.Count);
        Assert.True(root.Arms[0].Expression.IsMissing);
        Assert.IsType<DiscardPatternSyntax>(root.Arms[1].Pattern);
    }
}
