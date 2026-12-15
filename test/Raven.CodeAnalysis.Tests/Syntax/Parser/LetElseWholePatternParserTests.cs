using Raven.CodeAnalysis.Syntax.InternalSyntax.Parser;

namespace Raven.CodeAnalysis.Syntax.Parser.Tests;

[Trait("Target", "Shared")]
public sealed class LetElseWholePatternParserTests
{
    [Theory]
    [InlineData("candidate ??\n    Find()")]
    [InlineData("candidate\n    ?? Find()")]
    [InlineData("candidate +\n    offset")]
    [InlineData("\n    Find()")]
    public void GuardedInitializerCanContinueOnNextLine(string initializer)
    {
        var source = $"let item: int = {initializer} else {{ return }}";
        var parser = new StatementSyntaxParser(new BaseParseContext(new Lexer(new StringReader(source))));
        var statement = Assert.IsType<PatternDeclarationAssignmentStatementSyntax>(parser.ParseStatement().CreateRed());
        Assert.Empty(parser.Diagnostics);
        Assert.NotNull(statement.ElseClause);
        Assert.Equal(initializer.Trim(), statement.Right.ToString().Trim());
    }

    [Fact]
    public void SeparateDeclarationDoesNotBorrowFollowingGuard()
    {
        const string source = "let item: int = Find()\nlet other: int = Find() else { return }";
        var parser = new StatementSyntaxParser(new BaseParseContext(new Lexer(new StringReader(source))));
        Assert.IsType<LocalDeclarationStatementSyntax>(parser.ParseStatement().CreateRed());
        Assert.IsType<PatternDeclarationAssignmentStatementSyntax>(parser.ParseStatement().CreateRed());
        Assert.Empty(parser.Diagnostics);
    }

    [Theory]
    [InlineData("let", "add")]
    [InlineData("val", "remove")]
    [InlineData("var", "get")]
    public void TypedGuardAcceptsContextualIdentifier(string binding, string name)
    {
        var source = $"{binding} {name}: MethodSymbol = Find() else {{ return }}";
        var parser = new StatementSyntaxParser(new BaseParseContext(new Lexer(new StringReader(source))));
        var statement = Assert.IsType<PatternDeclarationAssignmentStatementSyntax>(parser.ParseStatement().CreateRed());
        Assert.Empty(parser.Diagnostics);
        Assert.Equal($"{name}: MethodSymbol", statement.Left.ToString());
        Assert.Equal("Find()", statement.Right.ToString());
        Assert.NotNull(statement.ElseClause);
    }

    [Theory]
    [InlineData("Widget { Name: \"item\" }", SyntaxKind.PropertyPattern)]
    [InlineData("Box<int> { Value: 1 }", SyntaxKind.PropertyPattern)]
    [InlineData("string { Length: 3 }", SyntaxKind.PropertyPattern)]
    [InlineData("{ Length: 3 }", SyntaxKind.PropertyPattern)]
    [InlineData("[item]", SyntaxKind.SequencePattern)]
    [InlineData("(first, second)", SyntaxKind.PositionalPattern)]
    public void GuardedDeclarationPreservesWholeDesignation(string pattern, SyntaxKind expectedKind)
    {
        var context = new BaseParseContext(new Lexer(new StringReader($"let {pattern} whole = value else {{ return }}")));
        var parser = new StatementSyntaxParser(context);
        var statement = Assert.IsType<PatternDeclarationAssignmentStatementSyntax>(parser.ParseStatement().CreateRed());
        Assert.Empty(parser.Diagnostics);
        Assert.Equal(expectedKind, statement.Left.Kind);
        var designation = statement.Left switch
        {
            PropertyPatternSyntax property => property.Designation,
            SequencePatternSyntax sequence => sequence.Designation,
            PositionalPatternSyntax positional => positional.Designation,
            _ => throw new InvalidOperationException()
        };
        Assert.Equal("whole", Assert.IsType<SingleVariableDesignationSyntax>(designation).Identifier.ValueText);
        Assert.NotNull(statement.ElseClause);
        Assert.Equal("value", statement.Right.ToString());
    }
}
