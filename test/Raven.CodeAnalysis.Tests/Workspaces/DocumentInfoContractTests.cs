using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public sealed class DocumentInfoContractTests
{
    private static DocumentInfo Create()
    {
        var id = DocumentId.CreateNew(ProjectId.CreateNew(SolutionId.CreateNew()));
        return DocumentInfo.Create(id, "a.rvn", SourceText.From("let x = 1"));
    }

    [Fact]
    public void NoOpChangesRetainIdentityAndTree()
    {
        var info = Create();
        var tree = info.GetOrCreateSyntaxTree(() => SyntaxTree.ParseText(info.Text));
        Assert.Same(info, info.WithText(info.Text));
        Assert.Same(info, info.WithName(info.Name));
        Assert.Same(info, info.WithFilePath(null));
        Assert.Same(tree, info.GetOrCreateSyntaxTree(() => throw new InvalidOperationException()));
    }

    [Theory]
    [InlineData("name")]
    [InlineData("path")]
    [InlineData("parse")]
    public void MetadataChangesInvalidateSyntax(string change)
    {
        var info = Create();
        var original = info.GetOrCreateSyntaxTree(() => SyntaxTree.ParseText(info.Text));
        var updated = change switch
        {
            "name" => info.WithName("b.rvn"),
            "path" => info.WithFilePath("src/a.rvn"),
            _ => info.WithParseOptionsChanged()
        };
        Assert.Equal(info.Id, updated.Id);
        Assert.True(updated.Version > info.Version);
        Assert.Same(info.Text, updated.Text);
        Assert.Equal(change == "name" ? "b.rvn" : info.Name, updated.Name);
        Assert.Equal(change == "path" ? "src/a.rvn" : null, updated.FilePath);
        Assert.Null(updated.GetOrCreateSyntaxTree(() => null));
        Assert.NotSame(original, updated.GetOrCreateSyntaxTree(() => SyntaxTree.ParseText(updated.Text)));
    }

    [Fact]
    public void TextChangeUpdatesCachedTreeWithoutTouchingOriginal()
    {
        var info = Create();
        var original = info.GetOrCreateSyntaxTree(() => SyntaxTree.ParseText(info.Text));
        var text = SourceText.From("let x = 2");
        var updated = info.WithText(text);
        Assert.Equal(info.Id, updated.Id);
        Assert.Same(text, updated.Text);
        Assert.True(updated.Version > info.Version);
        var tree = updated.GetOrCreateSyntaxTree(() => throw new InvalidOperationException());
        Assert.NotNull(tree);
        Assert.Equal("let x = 2", tree!.GetText().ToString());
        Assert.Equal("let x = 1", original!.GetText().ToString());
    }

    [Fact]
    public async Task RacingFactoriesReturnOnePublishedTree()
    {
        var info = Create();
        var first = SyntaxTree.ParseText(info.Text);
        var second = SyntaxTree.ParseText(info.Text);
        using var started = new ManualResetEventSlim();
        using var resume = new ManualResetEventSlim();
        var pending = Task.Run(() => info.GetOrCreateSyntaxTree(() =>
        {
            started.Set();
            Assert.True(resume.Wait(TimeSpan.FromSeconds(10)));
            return first;
        }));
        SyntaxTree? published;
        try
        {
            Assert.True(started.Wait(TimeSpan.FromSeconds(10)));
            published = info.GetOrCreateSyntaxTree(() => second);
        }
        finally
        {
            resume.Set();
        }
        Assert.Same(second, published);
        Assert.Same(published, await pending);
        Assert.Same(published, info.GetOrCreateSyntaxTree(() => null));
    }

    [Fact]
    public void TextAndVersionPreservesMutablePropertiesAndOptionalPath()
    {
        var info = Create();
        var pair = new TextAndVersion(info.Text, info.Version);
        Assert.Same(info.Text, pair.Text);
        Assert.Equal(info.Version, pair.Version);
        Assert.Null(pair.FilePath);
        var text = SourceText.From("let x = 2");
        pair.Text = text;
        pair.Version = info.Version.GetNewerVersion();
        pair.FilePath = "a.rvn";
        Assert.Same(text, pair.Text);
        Assert.True(pair.Version > info.Version);
        Assert.Equal("a.rvn", pair.FilePath);
    }
}
