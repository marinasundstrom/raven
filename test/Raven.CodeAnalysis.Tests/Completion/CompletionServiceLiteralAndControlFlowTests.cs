using System;
using System.Linq;

using Raven.CodeAnalysis;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Tests;

using Xunit;

namespace Raven.CodeAnalysis.Tests.Completion;

public class CompletionServiceLiteralAndControlFlowTests
{
    [Theory]
    [Trait("Target", "Shared")]
    [InlineData("let values: int[42] = ")]
    [InlineData("var values: int[42] = []\nvalues = ")]
    public void FixedLengthDoesNotBecomeAValueSuggestion(string code)
    {
        code = "func MakeValues() -> int[42] => []\n" + code;
        var tree = SyntaxTree.ParseText(code);
        var compilation = Compilation.Create("test", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.ConsoleApplication));
        var items = new CompletionService().GetCompletions(compilation, tree, code.Length).ToList();

        Assert.DoesNotContain(items, item => item.InsertionText == "42");
        var suggestion = Assert.Single(items.Where(item => item.InsertionText == "MakeValues()"));
        Assert.Equal(code.Length, suggestion.ReplacementSpan.Start);
        Assert.Equal(0, suggestion.ReplacementSpan.Length);
    }

    [Fact]
    [Trait("Target", "Shared")]
    public void FunctionInImplicitEntryPointAppearsBeforeAnyLocalVariables()
    {
        const string code = "func MakeValues() -> int => 1\nMak";
        var tree = SyntaxTree.ParseText(code);
        var compilation = Compilation.Create("test", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.ConsoleApplication));
        var items = new CompletionService().GetCompletions(compilation, tree, code.Length);

        var suggestion = Assert.Single(items.Where(item => item.InsertionText == "MakeValues()"));
        Assert.Equal("Mak", tree.GetText().ToString(suggestion.ReplacementSpan));
    }

    [Fact]
    public void GetCompletions_ForBacktickIdentifier_UsesBacktickInsertion()
    {
        var code = "let `total price` = 1;\ntot";
        var tree = SyntaxTree.ParseText(code);
        var compilation = Compilation.Create("test", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.ConsoleApplication));
        var items = new CompletionService().GetCompletions(compilation, tree, code.Length).ToList();
        Assert.Contains(items, item => item.InsertionText == "`total price`");
    }

    [Fact]
    public void GetCompletions_InGotoStatement_IncludesLabels()
    {
        var code = """
func Main() {
label:
    goto
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var compilation = Compilation.Create(
            "test",
            [syntaxTree],
            TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.ConsoleApplication));

        var service = new CompletionService();
        var position = code.LastIndexOf("goto", StringComparison.Ordinal) + "goto".Length;

        var items = service.GetCompletions(compilation, syntaxTree, position).ToList();

        Assert.Contains(items, i => i.DisplayText == "label");
    }

    [Fact]
    public void GetCompletions_ForEscapedIdentifier_UsesEscapedInsertion()
    {
        var code = """
let @if = 0;
@i
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var compilation = Compilation.Create(
            "test",
            [syntaxTree],
            TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.ConsoleApplication));

        var service = new CompletionService();
        var position = code.Length;

        var items = service.GetCompletions(compilation, syntaxTree, position).ToList();

        var escaped = Assert.Single(items.Where(i => i.DisplayText == "@if"));
        Assert.Equal("@if", escaped.InsertionText);
    }
}
