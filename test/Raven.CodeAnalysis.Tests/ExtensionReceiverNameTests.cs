using Raven.CodeAnalysis.Documentation;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis.Tests.Semantics;

[Trait("Target", "DotNet")]
public sealed class ExtensionReceiverNameTests
{
    [Fact]
    public void DotNet_TextReceiversAcceptNamedArguments()
    {
        var span = new TextSpan(2, 4);
        var inner = new TextSpan(3, 1);
        Assert.True(TextSpanExtensions.Contains(outerSpan: span, innerSpan: inner));
        Assert.False(TextSpanExtensions.Contains(span: span, position: 6));
        Assert.True(TextSpanExtensions.IntersectsWith(span: span, otherSpan: inner));
        Assert.Equal("plain", AnsiExtensions.StripAnsiCodes(text: "\u001b[31mplain\u001b[0m"));
    }

    [Fact]
    public void DotNet_TokenReceiverAcceptsNamedArguments()
    {
        var token = SyntaxTree.ParseText("if true {}").GetRoot().GetFirstToken();
        Assert.Equal(SyntaxKind.IfKeyword, token.Kind);
        Assert.True(SyntaxTokenExtension.IsKeyword(token: token));
        Assert.True(SyntaxTokenExtension.IsReservedWord(token: token));
        Assert.False(SyntaxTokenExtension.CanBeIdentifier(token: token));
    }

    [Fact]
    public void DotNet_DocumentationReceiverAcceptsNamedArguments()
    {
        var compilation = Compilation.Create("Docs", [], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var symbol = compilation.GetSpecialType(SpecialType.System_String);
        Assert.True(DocumentationIdExtensions.TryGetDocumentationId(symbol: symbol, id: out var id));
        Assert.Equal("T:System.String", id);
    }

    [Fact]
    public void DotNet_WorkspaceReceiverAcceptsNamedArguments()
    {
        var error = Assert.Throws<ArgumentNullException>(() => RavenWorkspaceExtensions.ToRavenWorkspace(workspace: null!));
        Assert.Equal("workspace", error.ParamName);
    }
}
