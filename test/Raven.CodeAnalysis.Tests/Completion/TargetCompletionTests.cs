using System.Collections.Generic;

using Raven.CodeAnalysis.Syntax;

namespace Raven.CodeAnalysis.Tests.Completion;

[Trait("Target", "Shared")]
public sealed class TargetCompletionTests
{
    [Theory]
    [InlineData("Item.Si~wrong: _", "Size", "Siwrong")]
    [InlineData("Item: { Si~wrong: _ }", "Size", "Siwrong")]
    [InlineData("Item: { ~ }", "Size", "")]
    [InlineData("Item.~", "Size", "")]
    [InlineData("It~wrong.Size: _", "Item", "Itwrong")]
    [InlineData("~", "Count", "")]
    public void FollowsOnlyPathSegmentsBeforeCaret(string path, string expected, string replacement)
    {
        var items = Complete($$"""
            record class Detail(Size: int, Name: string)
            record class Container(Item: Detail, Count: int)

            func Test(value: Container) -> bool {
                return value is Container { {{path}} }
            }
            """);
        var item = Assert.Single(items, candidate => candidate.DisplayText == expected);
        Assert.Equal(replacement.Length, item.ReplacementSpan.Length);
        Assert.DoesNotContain(items, candidate => candidate.DisplayText == (expected == "Size" ? "Count" : "Size"));
    }

    [Fact]
    public void PropertyPatternRequiresAccessibleGetter()
    {
        var items = Complete("""
            class Example {
                var Hidden: int { private get; set; }
                var Visible: int { get; private set; }
            }
            func Test(value: Example) -> bool {
                return value is Example { ~ }
            }
            """);
        Assert.Contains(items, item => item.DisplayText == "Visible");
        Assert.DoesNotContain(items, item => item.DisplayText == "Hidden");
    }

    [Fact]
    public void UnknownIntermediateDoesNotSuggestOuterMembers()
    {
        Assert.Empty(Complete("""
            record class Container(Count: int)
            func Test(value: Container) -> bool {
                return value is Container { Missing.~ }
            }
            """));
    }

    [Theory]
    [InlineData("let day: System.DayOfWeek = .Fr~wrong")]
    [InlineData("var day: System.DayOfWeek = .Monday\nday = .Fr~wrong")]
    [InlineData("class ChoiceAttribute : System.Attribute { init(day: System.DayOfWeek) {} }\n[Choice(.Fr~wrong)]\nclass Widget {}")]
    public void EnumTargetUsesOnlyPrefixBeforeCaret(string marked)
    {
        var friday = Assert.Single(Complete(marked));
        Assert.Equal("Friday", friday.DisplayText);
        Assert.Equal("Frwrong".Length, friday.ReplacementSpan.Length);
    }

    [Fact]
    public void AssignmentUsesPropertyAnnotationFromDeclaringTree()
    {
        var items = Complete("func Test(value: Calendar) { value.Day = .Fr~ }",
            "class Calendar { var Day: System.DayOfWeek { get; set; } }");
        Assert.Equal("Friday", Assert.Single(items).DisplayText);
    }

    [Fact]
    public void NullableUnionSuggestsNull()
        => Assert.Equal("null", Assert.Single(Complete("let x: string | null = ~")).DisplayText);

    private static List<CompletionItem> Complete(string marked, string? declaration = null)
    {
        var tree = SyntaxTree.ParseText(marked.Replace("~", ""), path: "query.rvn");
        SyntaxTree[] trees = declaration is null ? [tree] : [tree, SyntaxTree.ParseText(declaration, path: "types.rvn")];
        var compilation = Compilation.Create("test", trees,
            [MetadataReference.CreateFromFile(typeof(object).Assembly.Location)],
            new CompilationOptions(OutputKind.ConsoleApplication));
        compilation.EnsureSetup();
        var model = compilation.GetSemanticModel(tree);
        var caret = CompletionSite.Create(tree, marked.IndexOf('~'));
        var context = caret.Token.Parent!;
        var binder = model.GetBinder(context);
        model.EnsurePrecedingGlobalStatementsBoundForSemanticQuery(context);
        var receiver = new CompletionReceiver(model, binder, context, [], false);
        var targets = new TargetCompletion(new CompletionNameLookup(receiver), caret.Position, false);
        var items = new List<CompletionItem>();
        Assert.True(targets.TryAdd(caret.Token, caret.ForceInsertionAtCaret, new HashSet<string>(), items));
        return items;
    }
}
