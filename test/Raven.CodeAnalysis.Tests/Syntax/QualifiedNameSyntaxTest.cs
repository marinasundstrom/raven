using Raven.CodeAnalysis.Syntax;

using Xunit;

namespace Raven.CodeAnalysis.Syntax.Tests;

public class QualifiedNameSyntaxTest
{
    [Theory, Trait("Target", "Shared")]
    [InlineData("\n")]
    [InlineData("\r\n")]
    public void MissingRightIdentifierKeepsNewlineInsideQualifiedName(string newline)
    {
        var code = $"class SessionsStorage(\n    private val file: System.IO.{newline}) {{\n}}";
        var root = SyntaxTree.ParseText(code).GetRoot();
        var declaration = Assert.IsType<ClassDeclarationSyntax>(root.Members[0]);
        var parameter = Assert.Single(declaration.ParameterList!.Parameters);
        var qualified = Assert.IsType<QualifiedNameSyntax>(parameter.TypeAnnotation!.Type);

        Assert.True(qualified.GetLastToken(includeZeroWidth: true).IsMissing);
        Assert.Empty(qualified.GetTrailingTrivia());
        Assert.Equal("System.IO." + newline, qualified.ToString());
        Assert.Equal(code.Substring(qualified.Span.Start, qualified.Span.Length), qualified.ToString());
    }
}
