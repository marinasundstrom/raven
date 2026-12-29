using System;
using System.Collections.Generic;
using System.Linq;

using Raven.CodeAnalysis.Syntax;

using Xunit;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public sealed class SyntaxTokenListContractTests
{
    [Fact]
    public void AddRejectsAnUninitializedToken()
    {
        var list = SyntaxFactory.TokenList(SyntaxFactory.Identifier("first"));
        Assert.Throws<ArgumentException>("syntaxToken", () => list.Add(default));
        Assert.Equal("first", Assert.Single(list).Text);
    }

    [Fact]
    public void FactoryRejectsAnUninitializedTokenInASequence()
    {
        var tokens = new[] { SyntaxFactory.Identifier("first"), default };
        Assert.Throws<ArgumentException>("tokens", () => SyntaxFactory.TokenList(tokens));
    }

    [Fact]
    public void MissingTokensRetainTheirKindAndPositionAndInputIsReadOnce()
    {
        int passes = 0;
        IEnumerable<SyntaxToken> Tokens()
        {
            passes++;
            yield return SyntaxFactory.Identifier("abc");
            yield return SyntaxFactory.MissingToken(SyntaxKind.IdentifierToken);
        }

        var original = SyntaxFactory.TokenList(Tokens());
        var result = original.Add(SyntaxFactory.MissingToken(SyntaxKind.SemicolonToken));
        Assert.Equal(1, passes);
        Assert.Equal(2, original.Count);
        Assert.Equal(3, result.Count);
        Assert.Equal(3, result[1].SpanStart);
        Assert.Equal(3, result[2].SpanStart);
        Assert.Equal(SyntaxKind.IdentifierToken, result[1].Kind);
        Assert.Equal(SyntaxKind.SemicolonToken, result[2].Kind);
        Assert.All(result.Skip(1), token => Assert.True(token.IsMissing));
    }
}
