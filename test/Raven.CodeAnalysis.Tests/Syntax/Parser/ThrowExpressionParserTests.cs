using System.IO;

using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Syntax.InternalSyntax;
using Raven.CodeAnalysis.Syntax.InternalSyntax.Parser;

using Xunit;

namespace Raven.CodeAnalysis.Syntax.Parser.Tests;

public class ThrowExpressionParserTests
{
    [Fact]
    public void FactoryCanCreateBareThrow()
    {
        var statement = SyntaxFactory.ThrowStatement();
        Assert.Null(statement.Expression);
        Assert.Equal(SyntaxKind.ThrowKeyword, statement.ThrowKeyword.Kind);
    }

    [Theory]
    [InlineData("throw")]
    [InlineData("throw;")]
    [InlineData("throw\nNext()")]
    public void BareThrowHasNoOperandAndDoesNotConsumeNextLine(string source)
    {
        var tree = SyntaxTree.ParseText("func Run() { " + source + " }");
        Assert.Empty(tree.GetDiagnostics());
        var statement = Assert.Single(tree.GetRoot().DescendantNodes().OfType<ThrowStatementSyntax>());
        Assert.Null(statement.Expression);
        if (source.Contains("Next"))
            Assert.Single(tree.GetRoot().DescendantNodes().OfType<InvocationExpressionSyntax>());
    }

    [Fact]
    public void ThrowExpression_ParsesAsExpression()
    {
        var lexer = new Lexer(new StringReader("throw Exception(\"missing\")"));
        var context = new BaseParseContext(lexer);
        var parser = new ExpressionSyntaxParser(context);

        var expression = Assert.IsAssignableFrom<ExpressionSyntax>(parser.ParseExpression().CreateRed());
        var throwExpression = Assert.IsType<ThrowExpressionSyntax>(expression);

        Assert.Equal(SyntaxKind.ThrowKeyword, throwExpression.ThrowKeyword.Kind);
        Assert.IsType<InvocationExpressionSyntax>(throwExpression.Expression);
    }

    [Fact]
    public void NullCoalesce_WithThrowExpression_ParsesThrowOnRight()
    {
        var lexer = new Lexer(new StringReader("name ?? throw Exception(\"missing\")"));
        var context = new BaseParseContext(lexer);
        var parser = new ExpressionSyntaxParser(context);

        var expression = Assert.IsAssignableFrom<ExpressionSyntax>(parser.ParseExpression().CreateRed());
        var coalesce = Assert.IsType<NullCoalesceExpressionSyntax>(expression);
        Assert.IsType<ThrowExpressionSyntax>(coalesce.Right);
    }

    [Fact]
    public void ExpressionBlock_ParsesThrowAsExpressionStatement()
    {
        var lexer = new Lexer(new StringReader("{ throw Exception(\"missing\") }"));
        var context = new BaseParseContext(lexer);
        var parser = new ExpressionSyntaxParser(context);

        var block = Assert.IsType<BlockSyntax>(parser.ParseExpression().CreateRed());
        var statement = Assert.IsType<ExpressionStatementSyntax>(Assert.Single(block.Statements));

        Assert.IsType<ThrowExpressionSyntax>(statement.Expression);
    }
}
