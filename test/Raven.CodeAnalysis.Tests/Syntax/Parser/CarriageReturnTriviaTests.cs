using Raven.CodeAnalysis.Syntax.InternalSyntax.Parser;

namespace Raven.CodeAnalysis.Syntax.Parser.Tests;

[Trait("Target", "Shared")]
public sealed class CarriageReturnTriviaTests
{
    [Theory]
    [InlineData("\r")]
    [InlineData("\r\n")]
    [InlineData("\n")]
    [InlineData("\r\u2028")]
    [InlineData("\n\u2029")]
    public void MemberBoundariesPreserveOriginalText(string separator)
    {
        var source = "class C {" + separator + "val A: int => 1" + separator + "val B: int => 2" + separator + "}";
        var tree = SyntaxTree.ParseText(source);
        Assert.Equal(source, tree.GetRoot().ToFullString());
        Assert.Empty(tree.GetDiagnostics());
    }

    [Theory]
    [InlineData("\r", true, true, SyntaxKind.EndOfLineTrivia)]
    [InlineData("\r", false, false, SyntaxKind.CarriageReturnTrivia)]
    [InlineData("\r\n", true, false, SyntaxKind.CarriageReturnLineFeedTrivia)]
    [InlineData("\r\n", false, false, SyntaxKind.CarriageReturnLineFeedTrivia)]
    [InlineData("\r\n", false, true, SyntaxKind.EndOfLineTrivia)]
    public void RawAndNormalizedTrivia(string separator, bool merge, bool normalize, SyntaxKind expected)
    {
        var lexer = new Lexer(new StringReader("a" + separator + "b")) { MergeCarriageReturnAndLineFeed = merge };
        var context = new BaseParseContext(lexer) { UseEndOfLineTrivia = normalize };
        var trivia = context.ReadToken().TrailingTrivia;
        Assert.Equal(1, trivia.Count);
        Assert.Equal(expected, trivia[0].Kind);
        Assert.Equal(separator, trivia[0].Text);
    }
}
