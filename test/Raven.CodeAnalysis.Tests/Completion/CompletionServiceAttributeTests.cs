using System;
using System.Linq;

using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Tests;

using Xunit;

namespace Raven.CodeAnalysis.Tests.Completion;

public class CompletionServiceAttributeTests
{
    [Fact]
    [Trait("Target", "Shared")]
    public void OverloadedAttributeOffersTheOnlyEnumTarget()
    {
        const string code = """
            class ChoiceAttribute : System.Attribute {
                init(id: int, day: System.DayOfWeek) {}
                init(id: int, text: string) {}
            }

            [Choice(42, .Fr)]
            class Widget {}
            """;
        var tree = SyntaxTree.ParseText(code);
        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(tree)
            .AddReferences(TestMetadataReferences.Default);

        var position = code.IndexOf(".Fr", StringComparison.Ordinal) + 3;
        var items = new CompletionService().GetCompletions(compilation, tree, position);
        var friday = Assert.Single(items.Where(item => item.DisplayText == "Friday"));
        Assert.Equal("Fr", tree.GetText().ToString(friday.ReplacementSpan));
    }

    [Theory]
    [Trait("Target", "Shared")]
    [InlineData("Pu|ff", "Pure")]
    [InlineData("System.Obs|cure", "Obsolete")]
    public void AttributeNameFiltersAtCaretAndReplacesWholeIdentifier(string markedName, string expected)
    {
        var marked = $"class PureAttribute : System.Attribute {{}}\n[{markedName}]\nfunc Test() {{}}";
        var position = marked.IndexOf('|');
        var tree = SyntaxTree.ParseText(marked.Replace("|", ""));
        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(tree)
            .AddReferences(TestMetadataReferences.Default);

        var items = new CompletionService().GetCompletions(compilation, tree, position);
        var item = Assert.Single(items.Where(item => item.DisplayText == expected));
        Assert.Equal(expected, item.InsertionText);
        Assert.Equal(markedName.Split('.')[^1].Replace("|", ""), tree.GetText().ToString(item.ReplacementSpan));
    }

    [Fact]
    public void GetCompletions_InAttributeName_ReturnsAttributeTypesWithoutSuffix()
    {
        const string code = """
class PureAttribute : System.Attribute {
}

[Pu]
func Test() {
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(TestMetadataReferences.Default);

        var position = code.IndexOf("]", StringComparison.Ordinal);
        var items = new CompletionService().GetCompletions(compilation, syntaxTree, position).ToList();

        var item = Assert.Single(items.Where(static item => item.DisplayText == "Pure"));
        Assert.Equal("Pure", item.InsertionText);
    }

    [Fact]
    public void GetCompletions_InQualifiedAttributeName_ReturnsOnlyAttributeTypesWithoutSuffix()
    {
        const string code = """
[System.Runtime.CompilerServices.]
func Test() {
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(TestMetadataReferences.Default);

        var position = code.IndexOf("]", StringComparison.Ordinal);
        var items = new CompletionService().GetCompletions(compilation, syntaxTree, position).ToList();

        Assert.Contains(items, static item => item.DisplayText == "CompilerGenerated");
        Assert.DoesNotContain(items, static item => item.DisplayText == "Unsafe");
    }

    [Fact]
    public void GetCompletions_InQualifiedAttributeNamespace_ReturnsNamespacesAndAttributeTypes()
    {
        const string code = """
[System.]
func Test() {
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(TestMetadataReferences.Default);

        var position = code.IndexOf("]", StringComparison.Ordinal);
        var items = new CompletionService().GetCompletions(compilation, syntaxTree, position).ToList();

        Assert.Contains(items, static item => item.DisplayText == "Runtime");
        Assert.Contains(items, static item => item.DisplayText == "Obsolete");
        Assert.DoesNotContain(items, static item => item.DisplayText == "String");
    }
}
