using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis.Tests.Completion;

[Trait("Target", "Shared")]
public sealed class CompletionFallbackTests
{
    [Theory]
    [InlineData("ret|ired", "return", 7)]
    [InlineData("va|", "var", 2)]
    [InlineData("previous\r\n    |", "return", 0)]
    [InlineData("previous  |", "let", 0)]
    [InlineData("// ret|", null, 0)]
    [InlineData("let text = \"ret|\"", null, 0)]
    public async Task UnavailableModelUsesSameEditsInBothApis(string marked, string? expected, int length)
    {
        var position = marked.IndexOf('|');
        var tree = SyntaxTree.ParseText(marked.Remove(position, 1));
        var compilation = Compilation.Create("detached");
        var service = new CompletionService();
        var sync = service.GetCompletions(compilation, tree, position).ToArray();
        var asyncItems = await service.GetCompletionsAsync(compilation, tree, position);
        Assert.Equal(sync, asyncItems.ToArray());
        if (expected is null)
        {
            Assert.Empty(sync);
            return;
        }

        var item = Assert.Single(sync, item => item.DisplayText == expected);
        Assert.Equal(new TextSpan(length == 0 ? position : 0, length), item.ReplacementSpan);
        var metrics = service.GetCompletionsWithMetrics(compilation, tree, position);
        Assert.True(metrics.UsedFallback);
        Assert.Equal(nameof(ArgumentException), metrics.FailureType);
        Assert.Equal(sync, metrics.Items.ToArray());
    }

    [Fact]
    public async Task CancellationIsNotConvertedToKeywords()
    {
        var service = new CompletionService();
        await Assert.ThrowsAnyAsync<OperationCanceledException>(() => service.GetCompletionsAsync(
            Compilation.Create("detached"), SyntaxTree.ParseText("ret"), 3, new CancellationToken(true)));
    }
}
