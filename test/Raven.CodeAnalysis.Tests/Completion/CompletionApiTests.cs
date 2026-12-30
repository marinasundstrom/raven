using System.Linq;

using Raven.CodeAnalysis.Syntax;

using Xunit;

namespace Raven.CodeAnalysis.Tests.Completion;

[Trait("Target", "Shared")]
public class CompletionApiTests
{
    [Fact]
    public void SemanticModel_GetCompletions_DelegatesToCompletionService()
    {
        var code = "va";
        var syntaxTree = SyntaxTree.ParseText(code);
        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.ConsoleApplication))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(TestMetadataReferences.Default);

        var semanticModel = compilation.GetSemanticModel(syntaxTree);

        var fromApi = semanticModel.GetCompletions(code.Length)
            .Select(item => item.DisplayText)
            .ToArray();

        var fromService = new CompletionService()
            .GetCompletions(compilation, syntaxTree, code.Length)
            .Select(item => item.DisplayText)
            .ToArray();

        Assert.Equal(fromService, fromApi);
        Assert.Contains("var", fromApi);
    }

    [Fact]
    public void Compilation_GetCompletions_ForTree_UsesSemanticModelApi()
    {
        var code = "ret";
        var syntaxTree = SyntaxTree.ParseText(code);
        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.ConsoleApplication))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(TestMetadataReferences.Default);

        var fromCompilation = compilation.GetCompletions(syntaxTree, code.Length)
            .Select(item => item.DisplayText)
            .ToArray();

        var fromSemanticModel = compilation.GetSemanticModel(syntaxTree)
            .GetCompletions(code.Length)
            .Select(item => item.DisplayText)
            .ToArray();

        Assert.Equal(fromSemanticModel, fromCompilation);
        Assert.Contains("return", fromCompilation);
    }

    [Fact]
    public async Task AsyncEntryPointsPreserveMemberEdits()
    {
        const string code = "let text = \"abc\"\ntext.Lewrong";
        var position = code.IndexOf("wrong", StringComparison.Ordinal);
        var tree = SyntaxTree.ParseText(code);
        var compilation = Compilation.Create("test", [tree], TestMetadataReferences.Default);
        var model = compilation.GetSemanticModel(tree);

        var expected = Assert.Single(model.GetCompletions(position), item => item.DisplayText == "Length");
        Assert.Equal("Lewrong", code.Substring(expected.ReplacementSpan.Start, expected.ReplacementSpan.Length));
        var fromTree = await compilation.GetCompletionsAsync(tree, position);
        var fromModel = await model.GetCompletionsAsync(position);
        Assert.Contains(expected, fromTree);
        Assert.Contains(expected, fromModel);
    }

    [Theory]
    [InlineData(-1)]
    [InlineData(4)]
    public async Task EntryPointsRejectPositionsOutsideTheTree(int position)
    {
        var tree = SyntaxTree.ParseText("ret");
        var compilation = Compilation.Create("test", [tree], TestMetadataReferences.Default);
        var model = compilation.GetSemanticModel(tree);

        Assert.Throws<ArgumentOutOfRangeException>("position", () => model.GetCompletions(position));
        Assert.Throws<ArgumentOutOfRangeException>("position", () => compilation.GetCompletions(tree, position));
        await Assert.ThrowsAsync<ArgumentOutOfRangeException>(() => model.GetCompletionsAsync(position));
        await Assert.ThrowsAsync<ArgumentOutOfRangeException>(() => compilation.GetCompletionsAsync(tree, position));
    }

    [Fact]
    public async Task CompilationRequiresAnOwnedTree()
    {
        var compilation = Compilation.Create("test", [SyntaxTree.ParseText("ret")], TestMetadataReferences.Default);
        var detached = SyntaxTree.ParseText("ret");

        Assert.Throws<ArgumentNullException>("syntaxTree", () => compilation.GetCompletions(null!, 3));
        Assert.Throws<ArgumentException>("syntaxTree", () => compilation.GetCompletions(detached, 3));
        await Assert.ThrowsAsync<ArgumentNullException>(() => compilation.GetCompletionsAsync(null!, 3));
        await Assert.ThrowsAsync<ArgumentException>(() => compilation.GetCompletionsAsync(detached, 3));
    }

    [Fact]
    public async Task CanceledRequestLeavesTheModelUsable()
    {
        var tree = SyntaxTree.ParseText("ret");
        var compilation = Compilation.Create("test", [tree], TestMetadataReferences.Default);
        var model = compilation.GetSemanticModel(tree);
        var canceled = new CancellationToken(true);

        await Assert.ThrowsAnyAsync<OperationCanceledException>(() => model.GetCompletionsAsync(3, canceled));
        await Assert.ThrowsAnyAsync<OperationCanceledException>(() => compilation.GetCompletionsAsync(tree, 3, canceled));
        Assert.Contains(await model.GetCompletionsAsync(3), item => item.DisplayText == "return");
    }
}
