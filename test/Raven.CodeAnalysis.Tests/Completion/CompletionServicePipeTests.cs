using System;
using System.Linq;

using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Tests;

using Xunit;

namespace Raven.CodeAnalysis.Tests.Completion;

public class CompletionServicePipeTests
{
    [Theory]
    [Trait("Target", "Shared")]
    [InlineData("Wrong", "Wrap()")]
    [InlineData("Wrong()", "Wrap")]
    public void EditingPipeTargetUsesCaretPrefixAndPreservesArguments(string target, string insertion)
    {
        var code = "public func Wrap(value: int) -> int => value\nfunc Main() { let x = 1 |> " + target + " }";
        var tree = SyntaxTree.ParseText(code);
        var compilation = Compilation.Create("test", [tree], TestMetadataReferences.Default,
            new CompilationOptions(OutputKind.ConsoleApplication));
        var position = code.LastIndexOf("Wr", StringComparison.Ordinal) + 2;
        var items = new CompletionService().GetCompletions(compilation, tree, position);
        var item = Assert.Single(items.Where(item => item.DisplayText == "Wrap"));
        Assert.Equal(insertion, item.InsertionText);
        Assert.Equal("Wrong", tree.GetText().ToString(item.ReplacementSpan));
    }

    [Fact]
    public void GetCompletions_AfterPipeIdentifier_ReturnsApplicableInScopeFunctions()
    {
        var code = """
public func Wrap(value: int) -> string {
    return value.ToString()
}

public func WantsString(value: string) -> string {
    return value
}

public func NoInput() -> string {
    return ""
}

func Main() {
    let source: int = 1
    let result = source |> W
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.ConsoleApplication))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(TestMetadataReferences.Default);

        var service = new CompletionService();
        var position = code.LastIndexOf("W", StringComparison.Ordinal) + 1;
        var items = service.GetCompletions(compilation, syntaxTree, position).ToList();

        Assert.Contains(items, static item => item.DisplayText == "Wrap");
        Assert.DoesNotContain(items, static item => item.DisplayText == "WantsString");
        Assert.DoesNotContain(items, static item => item.DisplayText == "NoInput");
    }

    [Fact]
    public void GetCompletions_AfterPipeToken_ReturnsApplicableInScopeFunctions()
    {
        var code = """
public func Wrap(value: int) -> string {
    return value.ToString()
}

public func NoInput() -> string {
    return ""
}

func Main() {
    let source: int = 1
    let result = source |>
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.ConsoleApplication))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(TestMetadataReferences.Default);

        var service = new CompletionService();
        var position = code.LastIndexOf("|>", StringComparison.Ordinal) + "|>".Length;
        var items = service.GetCompletions(compilation, syntaxTree, position).ToList();

        Assert.Contains(items, static item => item.DisplayText == "Wrap");
        Assert.DoesNotContain(items, static item => item.DisplayText == "NoInput");
        Assert.DoesNotContain(items, static item => item.DisplayText == "return");
    }

    [Fact]
    public void GetCompletions_AfterPipeIdentifier_IncludesApplicableExtensionMethods()
    {
        var code = """
import System.Collections.Generic.*
import System.Linq.*

let numbers = List<int>()
let query = numbers |> Wh
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var references = TestMetadataReferences.Default
            .Concat([
                MetadataReference.CreateFromFile(typeof(Enumerable).Assembly.Location),
            ])
            .ToArray();

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.ConsoleApplication))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        compilation.EnsureSetup();

        var service = new CompletionService();
        var position = code.LastIndexOf("Wh", StringComparison.Ordinal) + "Wh".Length;
        var items = service.GetCompletions(compilation, syntaxTree, position).ToList();

        Assert.Contains(items, static item => item.Symbol is MethodSymbol { Name: "Where" });
    }

    [Fact]
    public void GetCompletions_AfterPipeToken_OnMemberAccessReceiver_ReturnsApplicableExtensions()
    {
        var code = """
import System.Collections.Generic.*
import System.Linq.*

class User {
}

class Db {
    public var Users: List<User> { get; set; }
}

func Main() {
    let db = Db()
    let query = db.Users |>
}
""";

        var syntaxTree = SyntaxTree.ParseText(code);
        var references = TestMetadataReferences.Default
            .Concat([
                MetadataReference.CreateFromFile(typeof(Enumerable).Assembly.Location),
            ])
            .ToArray();

        var compilation = Compilation.Create("test", new CompilationOptions(OutputKind.ConsoleApplication))
            .AddSyntaxTrees(syntaxTree)
            .AddReferences(references);

        compilation.EnsureSetup();

        var service = new CompletionService();
        var position = code.LastIndexOf("|>", StringComparison.Ordinal) + "|>".Length;
        var items = service.GetCompletions(compilation, syntaxTree, position).ToList();

        Assert.Contains(items, static item => item.Symbol is MethodSymbol { Name: "Where" });
        Assert.Contains(items, static item => item.Symbol is MethodSymbol { Name: "Select" });
    }
}
