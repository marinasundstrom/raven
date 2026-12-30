using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Syntax.InternalSyntax.Parser;

using static Raven.CodeAnalysis.TypeNameSyntaxFacts;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public sealed class TypeNameSyntaxFactsTests
{
    [Theory]
    [InlineData("Box<>", "Box`1", 1, true)]
    [InlineData("System.`Collections`.Generic.Dictionary<,>", "System.Collections.Generic.Dictionary`2", 2, true)]
    [InlineData("N.Triple<,,>", "N.Triple`3", 3, true)]
    [InlineData("N.Map<int, Box<string>>", "N.Map`2", 2, false)]
    public void TerminalArityIncludesEmptySlotsButExcludesNestedArguments(
        string source, string metadataName, int arity, bool omitted)
    {
        var name = Parse(source);
        var generic = Assert.IsType<GenericNameSyntax>(Terminal(name));
        Assert.Equal(arity, Arity(generic));
        Assert.Equal(omitted, HasOmittedTypeArguments(generic.TypeArgumentList));
        Assert.False(IsIncompleteImportName(name));
        Assert.Equal(metadataName, ImportMetadataName(name));
    }

    [Fact]
    public void PartiallyMissingArgumentListIsIncomplete()
    {
        var name = Parse("N.Pair<int,>");
        var generic = Assert.IsType<GenericNameSyntax>(Terminal(name));
        Assert.Equal(2, Arity(generic));
        Assert.False(HasOmittedTypeArguments(generic.TypeArgumentList));
        Assert.True(IsIncompleteImportName(name));
    }

    [Fact]
    public void ImportWithoutArgumentsUsesRequestedArityAndPreservesEscapedSpaces()
    {
        var name = Parse("N.`A B`");
        Assert.Equal("N.A B", ImportMetadataName(name));
        Assert.Equal("N.A B`2", ImportMetadataName(name, 2));
    }

    [Theory]
    [InlineData("Item", "Item")]
    [InlineData("N.Outer<A>.Inner<B, C>", "N.Outer.Inner")]
    [InlineData("A.B.C.D.E.F.G.H.I.J.`K L`", "A.B.C.D.E.F.G.H.I.J.K L")]
    public void FlattenPreservesIdentifierValuesInSourceOrder(string source, string expected)
        => Assert.Equal(expected.Split('.'), Flatten(Parse(source)));

    private static NameSyntax Parse(string source)
    {
        var parser = new NameSyntaxParser(new BaseParseContext(new Lexer(new StringReader(source))), true);
        var name = Assert.IsAssignableFrom<NameSyntax>(parser.ParseTypeName().CreateRed());
        Assert.Empty(parser.Diagnostics);
        Assert.Equal(source, name.ToFullString());
        return name;
    }
}
