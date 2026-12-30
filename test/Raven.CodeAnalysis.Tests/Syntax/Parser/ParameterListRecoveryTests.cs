using Raven.CodeAnalysis.Syntax.InternalSyntax.Parser;

namespace Raven.CodeAnalysis.Syntax.Parser.Tests;

[Trait("Target", "Shared")]
public sealed class ParameterListRecoveryTests
{
    [Theory]
    [InlineData("(a: int, + b: int)", false)]
    [InlineData("(a: int, + + b: int)", true)]
    [InlineData("(+ a: int)", true)]
    [InlineData("(a: int, +)", false)]
    public void UnexpectedTokenKeepsParameterSlotsAndSource(string source, bool statement)
    {
        var context = new BaseParseContext(new Lexer(new StringReader(source)));
        var list = statement
            ? new StatementSyntaxParser(context).ParseParameterList()
            : new TypeDeclarationParser(context).ParseParameterList();
        var syntax = Assert.IsType<ParameterListSyntax>(list.CreateRed());
        AssertRecovered(source, syntax, syntax.Parameters);
    }

    [Fact]
    public void UnexpectedTokenKeepsIndexerSlotsAndSource()
    {
        const string source = "[a: int, + b: int]";
        var parser = new TypeDeclarationParser(new BaseParseContext(new Lexer(new StringReader(source))));
        var syntax = Assert.IsType<BracketedParameterListSyntax>(parser.ParseBracketedParameterList().CreateRed());
        AssertRecovered(source, syntax, syntax.Parameters);
    }

    private static void AssertRecovered(string source, SyntaxNode syntax, SeparatedSyntaxList<ParameterSyntax> parameters)
    {
        Assert.Equal(source, syntax.ToFullString());
        Assert.Contains(parameters, parameter => parameter.Identifier.IsMissing);
        for (var i = 0; i < parameters.Count; i++)
        {
            Assert.NotNull(parameters[i]);
            if (i + 1 < parameters.Count)
                Assert.Equal(SyntaxKind.CommaToken, parameters.GetSeparator(i).Kind);
        }
    }
}
