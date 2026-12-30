using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public sealed class FileScopeContractTests
{
    [Fact]
    public void FileScopeDefersTopLevelMacroClassificationUntilBinding()
    {
        var tree = SyntaxTree.ParseText("GenerateModels! { model User }\nclass Existing {}");
        var compilation = Compilation.Create("FileScope", [tree]);
        var scope = compilation.GetFileScopeInfo(tree.GetRoot());
        Assert.True(scope.HasMacroCandidates);
        Assert.True(scope.HasNonGlobalMembers);
        var statement = Assert.IsType<ExpressionStatementSyntax>(Assert.Single(scope.Globals).Statement);
        Assert.IsType<FreestandingMacroExpressionSyntax>(statement.Expression);
    }

    [Theory]
    [InlineData("", 0, false, false)]
    [InlineData("let x = 1\nreturn x", 2, false, false)]
    [InlineData("namespace Example\nlet x = 1", 1, false, false)]
    [InlineData("namespace Example\nfunc Main() -> int => 42", 0, true, true)]
    [InlineData("namespace Outer { namespace Inner { func Main() -> int => 42 } }", 0, true, true)]
    [InlineData("class Program { static func Main() -> int => 42 }", 0, true, false)]
    [InlineData("func Helper() { func Main() {} }\nlet x = 1", 1, true, false)]
    [InlineData("namespace Example\nclass Box {}\nlet x = 1", 1, true, false)]
    public void FileScopeRetainsOnlyDirectExecutableStatements(string source, int count, bool hasMembers, bool hasMain)
    {
        var tree = SyntaxTree.ParseText(source);
        var root = tree.GetRoot();
        Assert.DoesNotContain(tree.GetDiagnostics(), item => item.Severity == DiagnosticSeverity.Error);
        var compilation = Compilation.Create("FileScope", [tree]);
        var scope = compilation.GetFileScopeInfo(root);
        Assert.Equal(count, scope.Globals.Count);
        Assert.Equal(hasMembers, compilation.HasNonGlobalMembers(root));
        Assert.Equal(hasMain, scope.HasMain);
        Assert.False(scope.HasMacroCandidates);
        var expected = root.DescendantNodes().OfType<GlobalStatementSyntax>()
            .Where(Compilation.IsBindableGlobalStatement).Select(global => global.Span);
        Assert.Equal(expected, scope.Globals.Select(global => global.Span));
    }

    [Theory]
    [InlineData("await Read()", true, false, false)]
    [InlineData("await for item in values {}", true, false, false)]
    [InlineData("yield 1", false, true, false)]
    [InlineData("let done = (yield from source)", false, true, false)]
    [InlineData("return", false, false, false)]
    [InlineData("return ()", false, false, false)]
    [InlineData("return await Read()", true, false, true)]
    [InlineData("if true { return 42 }", false, false, true)]
    [InlineData("func Nested() { yield 1; return await Read() }", false, false, false)]
    [InlineData("let f = func() { return await Read() }", false, false, false)]
    public void BodySearchStopsAtNestedFunctions(string source, bool awaits, bool yields, bool returnsValue)
    {
        var tree = SyntaxTree.ParseText(source);
        Assert.DoesNotContain(tree.GetDiagnostics(), item => item.Severity == DiagnosticSeverity.Error);
        var statement = Assert.IsType<GlobalStatementSyntax>(Assert.Single(tree.GetRoot().Members)).Statement;
        Assert.Equal(awaits, Compilation.ContainsAwaitExpressionOutsideNestedFunctions(statement));
        Assert.Equal(awaits, Compilation.ContainsAwaitExpressionOutsideNestedFunctions((SyntaxNode)statement));
        Assert.Equal(yields, Compilation.ContainsYieldOutsideNestedFunctions(statement));
        Assert.Equal(returnsValue, Compilation.ContainsNonUnitReturnOutsideNestedFunctions(statement));
    }
}
