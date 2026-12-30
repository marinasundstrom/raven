using System.Linq;

using Raven.CodeAnalysis.Syntax;

using Xunit;

namespace Raven.CodeAnalysis.Semantics.Tests;

public sealed class SemanticClassifierSyntaxTests
{
    [Theory]
    [InlineData("class Item {}\nlet result = Item()", SemanticClassification.Type)]
    [InlineData("class Item {}\nfunc Read(Item: int) -> int => Item", SemanticClassification.Parameter)]
    [InlineData("class Item {}\nlet Item = 1\nlet result = Item", SemanticClassification.Local)]
    public void SyntaxOnlyReferencesPreferDeclaredValuesOverTypes(string source, SemanticClassification expected)
    {
        var root = SyntaxTree.ParseText(source).GetRoot();
        var reference = root.DescendantTokens().Last(token => token.Text == "Item");
        var result = SemanticClassifier.Classify(root);

        Assert.Equal(expected, result.Tokens[reference]);
    }

    [Fact]
    public void SyntaxOnlyClassificationPreservesCommentsDirectivesAndInactiveText()
    {
        const string source = """
            #pragma warning disable RAV0103
            // leading
            let x = 1 /* trailing */
            #if NEVER
            let disabled = 42
            #endif
            """;
        var root = SyntaxTree.ParseText(source).GetRoot();
        var result = SemanticClassifier.Classify(root);
        var trivia = root.DescendantTrivia().Where(item => item.Kind is SyntaxKind.SingleLineCommentTrivia
            or SyntaxKind.MultiLineCommentTrivia or SyntaxKind.DirectiveTrivia or SyntaxKind.DisabledTextTrivia).ToArray();

        Assert.Contains(trivia, item => item.Kind == SyntaxKind.DisabledTextTrivia);
        Assert.Contains(trivia, item => item.Kind == SyntaxKind.SingleLineCommentTrivia);
        Assert.Contains(trivia, item => item.Kind == SyntaxKind.MultiLineCommentTrivia);
        Assert.Contains(trivia, item => item.Kind == SyntaxKind.DirectiveTrivia);
        foreach (var item in trivia)
            Assert.Equal(item.Kind == SyntaxKind.DisabledTextTrivia ? SemanticClassification.InactiveCode : SemanticClassification.Comment,
                result.Trivia[item]);
    }
}
