using System;
using System.Linq;

using Raven.CodeAnalysis.Syntax;

using Xunit;

namespace Raven.CodeAnalysis.Syntax.Parser.Tests;

public class InterpolatedStringTests
{
    [Theory]
    [InlineData("\n")]
    [InlineData("\r\n")]
    public void TaggedMultilinePartsRetainSourceEvenWhenDecodedTextIsEmpty(string newline)
    {
        var margin = newline + "    ";
        var source = "let text = \"\"\"" + margin + "$value" + margin + "\"\"\"";
        var tree = SyntaxTree.ParseText(source);
        var expression = Assert.Single(tree.GetRoot().DescendantNodes().OfType<InterpolatedStringExpressionSyntax>());
        var parts = InterpolationParts.Read(expression, includeEmptyText: true)
            .Where(p => p.Content is InterpolatedStringTextSyntax).ToArray();
        Assert.Equal(2, parts.Length);
        Assert.All(parts, p =>
        {
            Assert.Equal("", p.Text);
            Assert.Equal(margin, ((InterpolatedStringTextSyntax)p.Content).Token.Text);
        });
    }

    [Theory]
    [InlineData("let text = \"${`a}b`}\"")]
    [InlineData("let text = \"$`a}b`\"")]
    [InlineData("let text = \"${`a\"b`}\"")]
    public void Interpolation_AllowsBacktickIdentifiers(string source)
    {
        var tree = SyntaxTree.ParseText(source);
        Assert.Empty(tree.GetDiagnostics());
        var interpolation = Assert.Single(tree.GetRoot().DescendantNodes().OfType<InterpolationSyntax>());
        var identifier = Assert.IsType<IdentifierNameSyntax>(interpolation.Expression);
        Assert.StartsWith("`", identifier.Identifier.Text);
        Assert.DoesNotContain("`", identifier.Identifier.ValueText);
        Assert.Equal(source, tree.GetRoot().ToFullString());
    }

    [Fact]
    public void InterpolatedStringText_DecodesUnicodeEscapes()
    {
        var source = "let s = \"Start \\u{1F600} ${name} End\";";
        var tree = SyntaxTree.ParseText(source);
        var root = tree.GetRoot();
        var interpolated = root.DescendantNodes().OfType<InterpolatedStringExpressionSyntax>().Single();

        var leadingText = Assert.IsType<InterpolatedStringTextSyntax>(interpolated.Contents[0]);
        Assert.Equal("Start \U0001F600 ", leadingText.Token.ValueText);
    }

    [Fact]
    public void InterpolatedStringText_AllowsIdentifierShorthand()
    {
        var source = "let s = \"Hello $name!\";";
        var tree = SyntaxTree.ParseText(source);
        var root = tree.GetRoot();
        var interpolated = root.DescendantNodes().OfType<InterpolatedStringExpressionSyntax>().Single();

        Assert.Collection(
            interpolated.Contents,
            first =>
            {
                var leading = Assert.IsType<InterpolatedStringTextSyntax>(first);
                Assert.Equal("Hello ", leading.Token.ValueText);
            },
            second =>
            {
                var interpolation = Assert.IsType<InterpolationSyntax>(second);
                Assert.Equal(SyntaxKind.None, interpolation.OpenBraceToken.Kind);
                Assert.Equal("name", interpolation.Expression.ToString());
                Assert.Equal(SyntaxKind.None, interpolation.CloseBraceToken.Kind);
            },
            third =>
            {
                var trailing = Assert.IsType<InterpolatedStringTextSyntax>(third);
                Assert.Equal("!", trailing.Token.ValueText);
            });
    }

    [Fact]
    public void InterpolatedStringText_KeywordIdentifierShorthand_PreservesFollowingSpans()
    {
        var source = """
[RavenTaggedUnionJsonConverter("$case")]
union VehicleStatus {
}
""";
        var tree = SyntaxTree.ParseText(source);
        var root = tree.GetRoot();

        var interpolated = root.DescendantNodes().OfType<InterpolatedStringExpressionSyntax>().Single();
        var interpolation = Assert.IsType<InterpolationSyntax>(interpolated.Contents.Single());
        Assert.Equal("case", interpolation.Expression.ToString());
        Assert.Equal(5, interpolation.Span.Length);

        var union = root.DescendantNodes().OfType<UnionDeclarationSyntax>().Single();
        var lineSpan = union.UnionKeyword.GetLocation().GetLineSpan();

        Assert.Equal(1, lineSpan.StartLinePosition.Line);
        Assert.Equal(0, lineSpan.StartLinePosition.Character);
    }

    [Fact]
    public void InterpolatedStringText_AllowsEscapedIdentifierShorthand()
    {
        var source = @"let s = ""Cost \$value"";";
        var tree = SyntaxTree.ParseText(source);
        var root = tree.GetRoot();

        Assert.Empty(root.DescendantNodes().OfType<InterpolatedStringExpressionSyntax>());

        var literal = root.DescendantNodes().OfType<LiteralExpressionSyntax>().Single();
        Assert.Equal("Cost $value", literal.Token.ValueText);
    }

    [Fact]
    public void InterpolatedStringText_AllowsEscapedDollarBeforeInterpolation()
    {
        var source = @"let s = ""Cost \$${value}!"";";
        var tree = SyntaxTree.ParseText(source);
        var root = tree.GetRoot();
        var interpolated = root.DescendantNodes().OfType<InterpolatedStringExpressionSyntax>().Single();

        Assert.Collection(
            interpolated.Contents,
            first =>
            {
                var leading = Assert.IsType<InterpolatedStringTextSyntax>(first);
                Assert.Equal("Cost $", leading.Token.ValueText);
            },
            second =>
            {
                var interpolation = Assert.IsType<InterpolationSyntax>(second);
                Assert.Equal("value", interpolation.Expression.ToString());
            },
            third =>
            {
                var trailing = Assert.IsType<InterpolatedStringTextSyntax>(third);
                Assert.Equal("!", trailing.Token.ValueText);
            });
    }

    [Fact]
    public void InterpolatedStringText_TrailingSegmentDecodesUnicode()
    {
        var source = "let s = \"${value} \\u0041\";";
        var tree = SyntaxTree.ParseText(source);
        var root = tree.GetRoot();
        var interpolated = root.DescendantNodes().OfType<InterpolatedStringExpressionSyntax>().Single();

        var trailingText = Assert.IsType<InterpolatedStringTextSyntax>(interpolated.Contents[^1]);
        Assert.Equal(" A", trailingText.Token.ValueText);
    }

    [Fact]
    public void InterpolatedStringText_PreservesLeftToRightUnicodeSegments()
    {
        var source = "let s = \"こんにちは ${name} 世界\";";
        var tree = SyntaxTree.ParseText(source);
        var root = tree.GetRoot();
        var interpolated = root.DescendantNodes().OfType<InterpolatedStringExpressionSyntax>().Single();

        var leadingText = Assert.IsType<InterpolatedStringTextSyntax>(interpolated.Contents[0]);
        Assert.Equal("こんにちは ", leadingText.Token.ValueText);

        var trailingText = Assert.IsType<InterpolatedStringTextSyntax>(interpolated.Contents[^1]);
        Assert.Equal(" 世界", trailingText.Token.ValueText);
    }

    [Fact]
    public void InterpolatedStringText_PreservesRightToLeftUnicodeSegments()
    {
        var source = "let s = \"\u200Fمرحبا ${name} بالعالم\";";
        var tree = SyntaxTree.ParseText(source);
        var root = tree.GetRoot();
        var interpolated = root.DescendantNodes().OfType<InterpolatedStringExpressionSyntax>().Single();

        var leadingText = Assert.IsType<InterpolatedStringTextSyntax>(interpolated.Contents[0]);
        Assert.Equal("\u200Fمرحبا ", leadingText.Token.ValueText);

        var trailingText = Assert.IsType<InterpolatedStringTextSyntax>(interpolated.Contents[^1]);
        Assert.Equal(" بالعالم", trailingText.Token.ValueText);
    }

    [Fact]
    public void InterpolatedStringText_AllowsEscapedQuotes()
    {
        var source = "let s = \"Saw \\\"${text}\\\"\";";
        var tree = SyntaxTree.ParseText(source);
        var root = tree.GetRoot();
        var interpolated = root.DescendantNodes().OfType<InterpolatedStringExpressionSyntax>().Single();

        Assert.Equal(source, root.ToFullString());

        Assert.Collection(
            interpolated.Contents,
            first =>
            {
                var leading = Assert.IsType<InterpolatedStringTextSyntax>(first);
                Assert.Equal("Saw \"", leading.Token.ValueText);
            },
            second => Assert.IsType<InterpolationSyntax>(second),
            third =>
            {
                var trailing = Assert.IsType<InterpolatedStringTextSyntax>(third);
                Assert.Equal("\"", trailing.Token.ValueText);
            });
    }

    [Fact]
    public void InterpolatedStringText_AllowsQuotesInsideExpressions()
    {
        var source = "let s = \"Foo: ${\"Hej\"}\";";
        var tree = SyntaxTree.ParseText(source);
        var root = tree.GetRoot();
        var interpolated = root.DescendantNodes().OfType<InterpolatedStringExpressionSyntax>().Single();

        Assert.Collection(
            interpolated.Contents,
            first =>
            {
                var text = Assert.IsType<InterpolatedStringTextSyntax>(first);
                Assert.Equal("Foo: ", text.Token.ValueText);
            },
            second =>
            {
                var interpolation = Assert.IsType<InterpolationSyntax>(second);
                var literal = Assert.IsType<LiteralExpressionSyntax>(interpolation.Expression);
                Assert.Equal("Hej", literal.Token.ValueText);
            });
    }

    [Fact]
    public void InterpolatedStringText_AllowsQuotesInsideExpressionsWithOperators()
    {
        var source = "let s = \"Foo: ${\"Hej\" + \" Bob\"}\";";
        var tree = SyntaxTree.ParseText(source);
        var root = tree.GetRoot();
        var interpolated = root.DescendantNodes().OfType<InterpolatedStringExpressionSyntax>().Single();

        Assert.Collection(
            interpolated.Contents,
            first =>
            {
                var text = Assert.IsType<InterpolatedStringTextSyntax>(first);
                Assert.Equal("Foo: ", text.Token.ValueText);
            },
            second =>
            {
                var interpolation = Assert.IsType<InterpolationSyntax>(second);
                var binary = Assert.IsType<InfixOperatorExpressionSyntax>(interpolation.Expression);

                var leftLiteral = Assert.IsType<LiteralExpressionSyntax>(binary.Left);
                Assert.Equal("Hej", leftLiteral.Token.ValueText);

                var rightLiteral = Assert.IsType<LiteralExpressionSyntax>(binary.Right);
                Assert.Equal(" Bob", rightLiteral.Token.ValueText);
            });
    }

    [Fact]
    public void InterpolatedStringText_AllowsNestedInterpolatedStringsInsideExpressions()
    {
        var source = "let s = \"Foo: ${\"Hej\" + \" ${firstName} ${lastName}\"}\";";
        var tree = SyntaxTree.ParseText(source);
        var root = tree.GetRoot();
        var interpolated = root
            .DescendantNodes()
            .OfType<InterpolatedStringExpressionSyntax>()
            .First(s => s.Contents.OfType<InterpolatedStringTextSyntax>().Any(t => t.Token.ValueText == "Foo: "));

        Assert.Collection(
            interpolated.Contents,
            first =>
            {
                var text = Assert.IsType<InterpolatedStringTextSyntax>(first);
                Assert.Equal("Foo: ", text.Token.ValueText);
            },
            second =>
            {
                var interpolation = Assert.IsType<InterpolationSyntax>(second);
                var binary = Assert.IsType<InfixOperatorExpressionSyntax>(interpolation.Expression);

                var leftLiteral = Assert.IsType<LiteralExpressionSyntax>(binary.Left);
                Assert.Equal("Hej", leftLiteral.Token.ValueText);

                var nestedInterpolated = Assert.IsType<InterpolatedStringExpressionSyntax>(binary.Right);
                Assert.Collection(
                    nestedInterpolated.Contents,
                    nestedFirst =>
                    {
                        var leading = Assert.IsType<InterpolatedStringTextSyntax>(nestedFirst);
                        Assert.Equal(" ", leading.Token.ValueText);
                    },
                    nestedSecond =>
                    {
                        var firstNameInterpolation = Assert.IsType<InterpolationSyntax>(nestedSecond);
                        Assert.Equal("firstName", firstNameInterpolation.Expression.ToString());
                    },
                    nestedThird =>
                    {
                        var middle = Assert.IsType<InterpolatedStringTextSyntax>(nestedThird);
                        Assert.Equal(" ", middle.Token.ValueText);
                    },
                    nestedFourth =>
                    {
                        var lastNameInterpolation = Assert.IsType<InterpolationSyntax>(nestedFourth);
                        Assert.Equal("lastName", lastNameInterpolation.Expression.ToString());
                    });
            });
    }

    [Fact]
    public void InterpolatedStringText_AllowsEscapedSingleQuotesAndTabs()
    {
        var source = "let s = \"It\\'s ${text}\\'\\t\";";
        var tree = SyntaxTree.ParseText(source);
        var root = tree.GetRoot();
        var interpolated = root.DescendantNodes().OfType<InterpolatedStringExpressionSyntax>().Single();

        Assert.Collection(
            interpolated.Contents,
            first =>
            {
                var leading = Assert.IsType<InterpolatedStringTextSyntax>(first);
                Assert.Equal("It's ", leading.Token.ValueText);
            },
            second => Assert.IsType<InterpolationSyntax>(second),
            third =>
            {
                var trailing = Assert.IsType<InterpolatedStringTextSyntax>(third);
                Assert.Equal("'" + "\t", trailing.Token.ValueText);
            });
    }

    [Fact]
    public void InterpolatedStringText_SpansAccountForEscapes()
    {
        var source = """
let text = "value"
let message = "Saw \"${text}\""
let result = describe(null)
""";
        var tree = SyntaxTree.ParseText(source);
        var root = tree.GetRoot();
        var invocation = root.DescendantNodes().OfType<InvocationExpressionSyntax>().Single();

        var expectedStart = source.IndexOf("describe(null)", StringComparison.Ordinal);
        Assert.Equal(expectedStart, invocation.Span.Start);
        Assert.Equal("describe(null)".Length, invocation.Span.Length);
    }

    [Fact]
    public void InterpolatedStringText_EscapedDollarBeforeBracedInterpolation_IsLiteral()
    {
        var source = "let s = \"Cost \\${value}\";";
        var tree = SyntaxTree.ParseText(source);
        var root = tree.GetRoot();

        Assert.Empty(root.DescendantNodes().OfType<InterpolatedStringExpressionSyntax>());

        var literal = root.DescendantNodes().OfType<LiteralExpressionSyntax>().Single();
        Assert.Equal("Cost ${value}", literal.Token.ValueText);
    }

    [Fact]
    public void InterpolatedMultiLineString_AllowsIdentifierAndBracedForms()
    {
        var source = "let s = \"\"\"Hello $name\nCount: ${count + 1}\n\"\"\";";
        var tree = SyntaxTree.ParseText(source);
        var root = tree.GetRoot();

        var interpolated = root.DescendantNodes().OfType<InterpolatedStringExpressionSyntax>().Single();

        Assert.Collection(
            interpolated.Contents,
            first =>
            {
                var leading = Assert.IsType<InterpolatedStringTextSyntax>(first);
                Assert.Equal("Hello ", leading.Token.ValueText);
            },
            second =>
            {
                var interpolation = Assert.IsType<InterpolationSyntax>(second);
                Assert.Equal(SyntaxKind.None, interpolation.OpenBraceToken.Kind);
                Assert.Equal("name", interpolation.Expression.ToString());
                Assert.Equal(SyntaxKind.None, interpolation.CloseBraceToken.Kind);
            },
            third =>
            {
                var middle = Assert.IsType<InterpolatedStringTextSyntax>(third);
                Assert.Equal("\nCount: ", middle.Token.ValueText);
            },
            fourth =>
            {
                var interpolation = Assert.IsType<InterpolationSyntax>(fourth);
                Assert.Equal(SyntaxKind.OpenBraceToken, interpolation.OpenBraceToken.Kind);
                Assert.Equal("count + 1", interpolation.Expression.ToString());
                Assert.Equal(SyntaxKind.CloseBraceToken, interpolation.CloseBraceToken.Kind);
            },
            fifth =>
            {
                var trailing = Assert.IsType<InterpolatedStringTextSyntax>(fifth);
                Assert.Equal("\n", trailing.Token.ValueText);
            });
    }

    [Fact]
    public void InterpolatedMultiLineString_EscapedDollar_PreventsInterpolation()
    {
        var source = "let s = \"\"\"Cost \\${value}\n\"\"\";";
        var tree = SyntaxTree.ParseText(source);
        var root = tree.GetRoot();

        Assert.Empty(root.DescendantNodes().OfType<InterpolatedStringExpressionSyntax>());

        var literal = root.DescendantNodes().OfType<LiteralExpressionSyntax>().Single();
        Assert.Equal("Cost \\${value}\n", literal.Token.ValueText);
    }
}
