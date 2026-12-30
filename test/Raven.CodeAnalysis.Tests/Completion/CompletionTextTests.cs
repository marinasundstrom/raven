using System.Linq;

using Raven.CodeAnalysis.Syntax;

using Xunit;

namespace Raven.CodeAnalysis.Tests.Completion;

[Trait("Target", "Shared")]
public class CompletionTextTests
{
    [Theory]
    [InlineData("char", false, "char")]
    [InlineData("char", true, "@char")]
    [InlineData("class", false, "@class")]
    [InlineData("ClassName", true, "ClassName")]
    [InlineData("two words", true, "`two words`")]
    [InlineData("_", false, "`_`")]
    [InlineData("", true, "")]
    public void EscapesIdentifiersForTheCurrentTree(string name, bool enabled, string expected)
        => Assert.Equal(expected, CompletionText.EscapeIdentifierForInsertion(name, enabled));

    [Theory]
    [InlineData("@class", "CL", true)]
    [InlineData("@class", "@cl", true)]
    [InlineData("@class", "la", false)]
    [InlineData("class", "", true)]
    [InlineData("@", "a", false)]
    [InlineData("List", "lis", true)]
    public void MatchesOnlyLeadingTextIgnoringCaseAndOptionalEscape(string name, string prefix, bool matches)
        => Assert.Equal(matches, CompletionText.NameMatchesPrefix(name, prefix));

    [Fact]
    public void GenericDisplayAndDeduplicationDoNotChangeInsertion()
    {
        var compilation = Compilation.Create("test", [SyntaxTree.ParseText("")],
            [MetadataReference.CreateFromFile(typeof(object).Assembly.Location)],
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        var list = compilation.GetTypeByMetadataName("System.Collections.Generic.List`1")!;
        Assert.Equal(("List<T>", "List", "List`1"), CompletionText.CreateParts(list, true, false));
        var array = compilation.GetTypeByMetadataName("System.Array")!;
        var empty = Assert.Single(array.GetMembers("Empty").OfType<MethodSymbol>());
        Assert.Equal(("Empty<T>", "Empty()", "Empty`1"), CompletionText.CreateParts(empty, true, false));
        Assert.Equal(("Empty<T>", "Empty", "Empty`1"), CompletionText.CreateParts(empty, true, true));
        Assert.Contains("Empty", CompletionText.SafeToDisplayString(empty));
    }
}
