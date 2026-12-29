using Raven.CodeAnalysis;
using Raven.CodeAnalysis.Editing;
using Raven.CodeAnalysis.Text;

using Xunit;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public class EditorTests
{
    [Fact]
    public async Task InsertText_ShouldUpdateDocument()
    {
        var document = CreateDocument("Hello World");
        var editor = Editor.Create(document);
        editor.Insert(5, ",");
        var changed = editor.GetChangedDocument();
        var text = await changed.GetTextAsync();
        Assert.Equal("Hello, World", text.ToString());
    }

    [Fact]
    public async Task ReplaceText_ShouldUpdateDocument()
    {
        var document = CreateDocument("Hello World");
        var editor = Editor.Create(document);
        editor.Replace(new TextSpan(6, 5), "Universe");
        var changed = editor.GetChangedDocument();
        var text = await changed.GetTextAsync();
        Assert.Equal("Hello Universe", text.ToString());
    }

    [Fact]
    public async Task RemoveText_ShouldUpdateDocument()
    {
        var document = CreateDocument("Hello World");
        var editor = Editor.Create(document);
        editor.Remove(new TextSpan(5, 1));
        var changed = editor.GetChangedDocument();
        var text = await changed.GetTextAsync();
        Assert.Equal("HelloWorld", text.ToString());
    }

    [Fact]
    public async Task SequentialEditsUseCurrentOffsetsAndKeepPriorSnapshots()
    {
        var document = CreateDocument("let n = 1");
        var editor = Editor.Create(document);
        editor.Insert(0, "// keep\r\n");
        var intermediate = editor.GetChangedDocument();
        editor.Replace(new TextSpan(17, 1), "42");
        editor.Remove(new TextSpan(0, 9));
        var final = editor.GetChangedDocument();

        Assert.Same(document, editor.OriginalDocument);
        Assert.Equal(document.Id, final.Id);
        Assert.Equal("let n = 1", (await document.GetTextAsync()).ToString());
        Assert.Equal("// keep\r\nlet n = 1", (await intermediate.GetTextAsync()).ToString());
        Assert.Equal("let n = 42", (await final.GetTextAsync()).ToString());
    }

    [Fact]
    public async Task InvalidEditsLeaveTheCurrentSnapshotIntact()
    {
        Assert.Throws<ArgumentNullException>("document", () => Editor.Create(null!));
        var editor = Editor.Create(CreateDocument("abc"));
        editor.Insert(3, "d");
        Assert.Throws<ArgumentNullException>("newText", () => editor.Insert(0, null!));
        Assert.Throws<ArgumentNullException>("newText", () => editor.Replace(default, null!));
        Assert.Throws<ArgumentOutOfRangeException>(() => editor.Insert(5, "e"));
        Assert.Throws<ArgumentOutOfRangeException>(() => editor.Remove(new TextSpan(3, 2)));
        Assert.Equal("abcd", (await editor.GetChangedDocument().GetTextAsync()).ToString());
    }

    private static Document CreateDocument(string text)
    {
        var source = SourceText.From(text);
        var solution = new Solution(HostServices.Default);
        var projectId = ProjectId.CreateNew(solution.Id);
        solution = solution.AddProject(projectId, "P");
        var documentId = DocumentId.CreateNew(projectId);
        solution = solution.AddDocument(documentId, "Test", source);
        return solution.GetDocument(documentId)!;
    }
}

