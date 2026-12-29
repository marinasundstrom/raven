using System;
using System.Collections.Generic;
using System.Linq;

using Raven.CodeAnalysis.Syntax;

using Xunit;

namespace Raven.CodeAnalysis.Tests.Completion;

[Trait("Target", "Shared")]
public class ValueCompletionTests
{
    [Theory]
    [InlineData("int[42]", false)]
    [InlineData("int[42][]", false)]
    [InlineData("string | null", true)]
    [InlineData("(int | null)[]", false)]
    [InlineData("string | (int | null)", true)]
    public void OnlyTopLevelAlternativesContributeNull(string annotation, bool expected)
    {
        var tree = SyntaxTree.ParseText($"let x: {annotation} = value");
        var declaration = tree.GetRoot().DescendantNodes().OfType<VariableDeclaratorSyntax>().Single();
        var type = ValueCompletion.GetAnnotation(declaration);
        Assert.NotNull(type);
        Assert.Equal(annotation, type!.ToString());
        Assert.Equal(expected, ValueCompletion.HasNullAlternative(type));
        Assert.True(ValueCompletion.IsValueStart(declaration.Initializer!.EqualsToken));
    }

    [Fact]
    public void AssignmentTargetIsAvailableOnlyAfterOperator()
    {
        var tree = SyntaxTree.ParseText("var x = 1\nx = 2");
        var token = tree.GetRoot().FindToken(12);
        Assert.True(ValueCompletion.IsValueStart(token));
        Assert.Null(ValueCompletion.GetAssignmentLeft(token, token.Span.Start));
        Assert.Equal("x", ValueCompletion.GetAssignmentLeft(token, token.Span.End)?.ToString());
    }

    [Theory]
    [InlineData("S", true)]
    [InlineData("@S", true)]
    [InlineData("@s", false)]
    [InlineData("", false)]
    public void ValueCandidatesRespectTypePrefixAndDeduplicateSymbols(string prefix, bool allowTypes)
    {
        var compilation = Compilation.Create("test", [SyntaxTree.ParseText("")],
            [MetadataReference.CreateFromFile(typeof(object).Assembly.Location)],
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var text = compilation.GetTypeByMetadataName("System.String")!;
        var values = new ValueCompletion(prefix, default, false, false);
        Assert.Equal(allowTypes, values.AllowsTypes);
        Assert.Equal(allowTypes, ValueCompletion.IsValueSymbol(text, values.AllowsTypes));
        Assert.Null(ValueCompletion.GetLiteralItem(text, 3));
        var item = ValueCompletion.GetLiteralItem(compilation.NullTypeSymbol, 3);
        Assert.Equal("null", item?.InsertionText);
        Assert.Equal(3, item!.ReplacementSpan.Start);

        var items = new List<CompletionItem>();
        var seen = new HashSet<string>();
        var unfiltered = new ValueCompletion("", default, false, false);
        unfiltered.AddSymbol(text, seen, items);
        unfiltered.AddSymbol(text, seen, items);
        Assert.Same(text, Assert.Single(items).Symbol);
        unfiltered.AddKeywords(seen, items);
        unfiltered.AddKeywords(seen, items);
        Assert.Single(items.Where(item => item.InsertionText == "let"));
    }
}
