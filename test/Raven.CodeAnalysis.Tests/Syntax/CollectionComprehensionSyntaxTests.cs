using Raven.CodeAnalysis.Syntax;

using Xunit;

namespace Raven.CodeAnalysis.Syntax.Tests;

public class CollectionComprehensionSyntaxTests
{
    [Theory]
    [Trait("Target", "Shared")]
    [InlineData("[:]")]
    [InlineData("[: 1]")]
    [InlineData("[1:]")]
    [InlineData("[...: 1]")]
    [InlineData("[...1:]")]
    [InlineData("[for x in xs => : x]")]
    [InlineData("[for x in xs => x:]")]
    public void DictionaryEntryRequiresKeyAndValue(string literal)
    {
        var tree = SyntaxTree.ParseText($"let values = {literal}");
        Assert.Contains(tree.GetDiagnostics(), diagnostic => diagnostic.Descriptor == CompilerDiagnostics.ExpressionExpected);
        Assert.Equal(literal, tree.GetRoot().DescendantNodes().OfType<CollectionExpressionSyntax>().Single().ToString());
    }

    [Fact]
    public void SpreadFactories_UseSpreadPunctuation()
    {
        var items = SyntaxFactory.IdentifierName("items");
        var spread = SyntaxFactory.SpreadElement(items);
        var dictionarySpread = SyntaxFactory.DictionarySpreadElement(items, items);
        Assert.Equal(SyntaxKind.DotDotDotToken, spread.DotDotDotToken.Kind);
        Assert.Equal(SyntaxKind.DotDotDotToken, dictionarySpread.DotDotDotToken.Kind);
    }

    [Fact]
    public void CollectionComprehension_ParsesWithoutFilter()
    {
        var tree = SyntaxTree.ParseText("let xs = [for n in numbers => n * n]");
        var collection = tree.GetRoot().DescendantNodes().OfType<CollectionExpressionSyntax>().Single();

        var comprehension = Assert.IsType<CollectionComprehensionElementSyntax>(collection.Elements[0]);
        Assert.Equal("for", comprehension.ForKeyword.Text);
        Assert.Equal(SyntaxKind.None, comprehension.BindingKeyword.Kind);
        Assert.Equal("n", Assert.IsType<IdentifierNameSyntax>(comprehension.Target).Identifier.Text);
        Assert.Equal("in", comprehension.InKeyword.Text);
        Assert.Equal(SyntaxKind.None, comprehension.IfKeyword.Kind);
        Assert.Null(comprehension.Condition);
    }

    [Fact]
    public void CollectionComprehension_ParsesWithFilter()
    {
        var tree = SyntaxTree.ParseText("let xs = [for n in numbers if n % 2 == 0 => n]");
        var collection = tree.GetRoot().DescendantNodes().OfType<CollectionExpressionSyntax>().Single();

        var comprehension = Assert.IsType<CollectionComprehensionElementSyntax>(collection.Elements[0]);
        Assert.Equal("if", comprehension.IfKeyword.Text);
        Assert.NotNull(comprehension.Condition);
        Assert.Equal("n", Assert.IsType<IdentifierNameSyntax>(comprehension.Selector).Identifier.Text);
    }

    [Fact]
    public void CollectionExpression_Spread_DotDotDot_Parses()
    {
        var tree = SyntaxTree.ParseText("let xs = [...items]");
        var collection = tree.GetRoot().DescendantNodes().OfType<CollectionExpressionSyntax>().Single();

        var spread = Assert.IsType<SpreadElementSyntax>(collection.Elements[0]);
        Assert.Equal(SyntaxKind.DotDotDotToken, spread.DotDotDotToken.Kind);
    }

    [Fact]
    public void NegatedCollectionExpression_ParsesLogicalNot()
    {
        var tree = SyntaxTree.ParseText("let xs = ![1, 2, 3]");
        var collection = tree.GetRoot().DescendantNodes().OfType<CollectionExpressionSyntax>().Single();

        Assert.Empty(tree.GetDiagnostics());
        Assert.Equal(SyntaxKind.LogicalNotExpression, collection.Parent!.Kind);
        Assert.Equal(3, collection.Elements.Count);
    }

    [Fact]
    public void ArrayExpression_ParsesPipeDelimitedLiteral()
    {
        var tree = SyntaxTree.ParseText("let xs = [|1, 2, 3|]");
        var array = tree.GetRoot().DescendantNodes().OfType<ArrayExpressionSyntax>().Single();

        Assert.Equal(SyntaxKind.OpenArrayToken, array.OpenArrayToken.Kind);
        Assert.Equal(SyntaxKind.CloseArrayToken, array.CloseArrayToken.Kind);
        Assert.True(array.IsArrayByDefault);
        Assert.Equal(3, array.Elements.Count);
    }

    [Fact]
    public void CollectionExpression_RangeElement_ParsesAsRangeExpression()
    {
        var tree = SyntaxTree.ParseText("let xs = [1..=10, 42]");
        var collection = tree.GetRoot().DescendantNodes().OfType<CollectionExpressionSyntax>().Single();

        var element = Assert.IsType<ExpressionElementSyntax>(collection.Elements[0]);
        var range = Assert.IsType<RangeExpressionSyntax>(element.Expression);

        Assert.Equal(SyntaxKind.DotDotToken, range.DotDotToken.Kind);
    }

    [Fact]
    public void CollectionExpression_DictionaryElement_Parses()
    {
        var tree = SyntaxTree.ParseText("let xs = [\"a\": 1, \"b\": 2]");
        var collection = tree.GetRoot().DescendantNodes().OfType<CollectionExpressionSyntax>().Single();

        var first = Assert.IsType<DictionaryElementSyntax>(collection.Elements[0]);
        Assert.IsType<LiteralExpressionSyntax>(first.Key);
        Assert.Equal(SyntaxKind.ColonToken, first.ColonToken.Kind);
        Assert.IsType<LiteralExpressionSyntax>(first.Value);

        var second = Assert.IsType<DictionaryElementSyntax>(collection.Elements[1]);
        Assert.IsType<LiteralExpressionSyntax>(second.Key);
        Assert.Equal(SyntaxKind.ColonToken, second.ColonToken.Kind);
        Assert.IsType<LiteralExpressionSyntax>(second.Value);
    }

    [Fact]
    public void CollectionExpression_DictionarySpreadElement_Parses()
    {
        var tree = SyntaxTree.ParseText("let xs = [...\"a\": 1, ...otherMap]");
        var collection = tree.GetRoot().DescendantNodes().OfType<CollectionExpressionSyntax>().Single();

        var first = Assert.IsType<DictionarySpreadElementSyntax>(collection.Elements[0]);
        Assert.Equal(SyntaxKind.DotDotDotToken, first.DotDotDotToken.Kind);
        Assert.Equal(SyntaxKind.ColonToken, first.ColonToken.Kind);

        var second = Assert.IsType<SpreadElementSyntax>(collection.Elements[1]);
        Assert.Equal(SyntaxKind.DotDotDotToken, second.DotDotDotToken.Kind);
    }

    [Fact]
    public void CollectionExpression_DictionaryComprehension_Parses()
    {
        var tree = SyntaxTree.ParseText("let xs = [for n in numbers if n > 0 => n: n * n]");
        var collection = tree.GetRoot().DescendantNodes().OfType<CollectionExpressionSyntax>().Single();

        var comprehension = Assert.IsType<DictionaryComprehensionElementSyntax>(collection.Elements[0]);
        Assert.Equal("if", comprehension.IfKeyword.Text);
        Assert.NotNull(comprehension.Condition);
        Assert.IsType<IdentifierNameSyntax>(comprehension.KeySelector);
        Assert.NotNull(comprehension.ValueSelector);
    }

    [Fact]
    public void CollectionComprehension_WithDeconstructionTarget_Parses()
    {
        var tree = SyntaxTree.ParseText("let xs = [for let (id, name) in people => name]");
        var collection = tree.GetRoot().DescendantNodes().OfType<CollectionExpressionSyntax>().Single();

        var comprehension = Assert.IsType<CollectionComprehensionElementSyntax>(collection.Elements[0]);
        Assert.Equal(SyntaxKind.LetKeyword, comprehension.BindingKeyword.Kind);
        var target = Assert.IsType<PositionalPatternSyntax>(comprehension.Target);
        Assert.Equal(2, target.Elements.Count);
    }

    [Fact]
    public void CollectionComprehension_WithImplicitTypedDeconstructionTarget_Parses()
    {
        var tree = SyntaxTree.ParseText("let xs = [for let (key: string, value: int) in pairs => key]");
        var collection = tree.GetRoot().DescendantNodes().OfType<CollectionExpressionSyntax>().Single();

        var comprehension = Assert.IsType<CollectionComprehensionElementSyntax>(collection.Elements[0]);
        Assert.Equal(SyntaxKind.LetKeyword, comprehension.BindingKeyword.Kind);
        var target = Assert.IsType<PositionalPatternSyntax>(comprehension.Target);

        Assert.Collection(
            target.Elements,
            element =>
            {
                element.NameColon.ShouldBeNull();
                var variable = Assert.IsType<VariablePatternSyntax>(element.Pattern);
                var typed = Assert.IsType<TypedVariableDesignationSyntax>(variable.Designation);
                typed.TypeAnnotation.Type.ToString().ShouldBe("string");
            },
            element =>
            {
                element.NameColon.ShouldBeNull();
                var variable = Assert.IsType<VariablePatternSyntax>(element.Pattern);
                var typed = Assert.IsType<TypedVariableDesignationSyntax>(variable.Designation);
                typed.TypeAnnotation.Type.ToString().ShouldBe("int");
            });
    }

    [Fact]
    public void CollectionExpression_DictionaryComprehension_WithDeconstructionTarget_Parses()
    {
        var tree = SyntaxTree.ParseText("let xs = [for let (key, value) in pairs => key: value]");
        var collection = tree.GetRoot().DescendantNodes().OfType<CollectionExpressionSyntax>().Single();

        var comprehension = Assert.IsType<DictionaryComprehensionElementSyntax>(collection.Elements[0]);
        Assert.Equal(SyntaxKind.LetKeyword, comprehension.BindingKeyword.Kind);
        var target = Assert.IsType<PositionalPatternSyntax>(comprehension.Target);
        Assert.Equal(2, target.Elements.Count);
    }

    [Fact]
    public void DictionaryComprehension_WithImplicitTypedDeconstructionTarget_Parses()
    {
        var tree = SyntaxTree.ParseText("let xs = [for let (key: string, value: int) in pairs => key: value]");
        var collection = tree.GetRoot().DescendantNodes().OfType<CollectionExpressionSyntax>().Single();

        var comprehension = Assert.IsType<DictionaryComprehensionElementSyntax>(collection.Elements[0]);
        Assert.Equal(SyntaxKind.LetKeyword, comprehension.BindingKeyword.Kind);
        var target = Assert.IsType<PositionalPatternSyntax>(comprehension.Target);

        Assert.Collection(
            target.Elements,
            element =>
            {
                element.NameColon.ShouldBeNull();
                var variable = Assert.IsType<VariablePatternSyntax>(element.Pattern);
                var typed = Assert.IsType<TypedVariableDesignationSyntax>(variable.Designation);
                typed.TypeAnnotation.Type.ToString().ShouldBe("string");
            },
            element =>
            {
                element.NameColon.ShouldBeNull();
                var variable = Assert.IsType<VariablePatternSyntax>(element.Pattern);
                var typed = Assert.IsType<TypedVariableDesignationSyntax>(variable.Designation);
                typed.TypeAnnotation.Type.ToString().ShouldBe("int");
            });
    }

    [Fact]
    public void CollectionComprehension_WithGuardedBindingTarget_Parses()
    {
        var tree = SyntaxTree.ParseText("let xs = [for let (id, amount when 100..=300) in orders => amount]");
        var collection = tree.GetRoot().DescendantNodes().OfType<CollectionExpressionSyntax>().Single();

        var comprehension = Assert.IsType<CollectionComprehensionElementSyntax>(collection.Elements[0]);
        var target = Assert.IsType<PositionalPatternSyntax>(comprehension.Target);
        var guarded = Assert.IsType<GuardedPatternSyntax>(target.Elements[1].Pattern);

        Assert.IsType<VariablePatternSyntax>(guarded.Pattern);
        Assert.IsType<RangePatternSyntax>(guarded.WhenClause.Guard);
    }

    [Fact]
    public void CollectionExpression_CommaSeparated_Parses()
    {
        var tree = SyntaxTree.ParseText("let xs = [1, 2, 3]");
        var collection = tree.GetRoot().DescendantNodes().OfType<CollectionExpressionSyntax>().Single();

        Assert.Equal(3, collection.Elements.Count);
        Assert.Equal(SyntaxKind.OpenBracketToken, collection.OpenBracketToken.Kind);
    }

    [Fact]
    public void CollectionExpression_NewlineSeparated_UsesImplicitSeparators()
    {
        var tree = SyntaxTree.ParseText(
            """
            let xs = [
                1
                2
                3
            ]
            """);
        var collection = tree.GetRoot().DescendantNodes().OfType<CollectionExpressionSyntax>().Single();

        Assert.Empty(tree.GetDiagnostics());
        Assert.Equal(3, collection.Elements.Count);
        Assert.Equal(SyntaxKind.None, collection.Elements.GetSeparator(0).Kind);
        Assert.Equal(SyntaxKind.None, collection.Elements.GetSeparator(1).Kind);
        Assert.Equal(SyntaxKind.OpenBracketToken, collection.OpenBracketToken.Kind);
    }

    [Fact]
    public void ArrayExpression_NewlineSeparated_UsesImplicitSeparators()
    {
        var tree = SyntaxTree.ParseText(
            """
            let xs = [|
                1
                2
                3
            |]
            """);
        var array = tree.GetRoot().DescendantNodes().OfType<ArrayExpressionSyntax>().Single();

        Assert.Empty(tree.GetDiagnostics());
        Assert.Equal(3, array.Elements.Count);
        Assert.Equal(SyntaxKind.None, array.Elements.GetSeparator(0).Kind);
        Assert.Equal(SyntaxKind.None, array.Elements.GetSeparator(1).Kind);
    }

    [Fact]
    public void CollectionExpression_SemicolonSeparated_ProducesDiagnostic()
    {
        var tree = SyntaxTree.ParseText("let xs = [1; 2; 3]");
        var collection = tree.GetRoot().DescendantNodes().OfType<CollectionExpressionSyntax>().Single();

        Assert.Contains(tree.GetDiagnostics(), diagnostic => diagnostic.Descriptor == CompilerDiagnostics.CharacterExpected);
        Assert.Equal(3, collection.Elements.Count);
        Assert.Equal(SyntaxKind.SemicolonToken, collection.Elements.GetSeparator(0).Kind);
        Assert.Equal(SyntaxKind.SemicolonToken, collection.Elements.GetSeparator(1).Kind);
    }

    [Fact]
    public void CollectionExpression_SameLineWithoutComma_ProducesDiagnostic()
    {
        var tree = SyntaxTree.ParseText("let xs = [1 2 3]");
        var collection = tree.GetRoot().DescendantNodes().OfType<CollectionExpressionSyntax>().Single();

        Assert.Contains(tree.GetDiagnostics(), diagnostic => diagnostic.Descriptor == CompilerDiagnostics.CharacterExpected);
        Assert.Equal(3, collection.Elements.Count);
        Assert.Equal(SyntaxKind.CommaToken, collection.Elements.GetSeparator(0).Kind);
        Assert.True(collection.Elements.GetSeparator(0).IsMissing);
        Assert.Equal(SyntaxKind.CommaToken, collection.Elements.GetSeparator(1).Kind);
        Assert.True(collection.Elements.GetSeparator(1).IsMissing);
    }
}
