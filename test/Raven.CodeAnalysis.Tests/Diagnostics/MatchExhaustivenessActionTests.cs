using Raven.CodeAnalysis.Diagnostics;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis.Tests.Diagnostics;

[Trait("Target", "Shared")]
public sealed class MatchExhaustivenessActionTests
{
    private const string Stub = " => throw System.NotImplementedException()";

    [Theory]
    [InlineData("\n", "match flag")]
    [InlineData("\r\n", "flag match")]
    [InlineData("\r", "match flag")]
    public void AddsArmInsideInlineBody(string newline, string match)
    {
        var prefix = "func Read(flag: bool) -> int {" + newline + "    return " + match + " { true => 1";
        Check(prefix + " }" + newline + "}", prefix + newline + "        false" + Stub + newline + "    }" + newline + "}");
    }

    [Fact]
    public void NestedPostfixArmTargetsTheInnerMatch()
    {
        const string prefix = "func Read(a: bool, b: bool) -> int {\n    return match a {\n        true => b match {\n            true => 1\n";
        const string suffix = "        }\n        false => 2\n    }\n}";
        Check(prefix + suffix, prefix + "            false" + Stub + "\n" + suffix);
    }

    [Fact]
    public void KeepsIndentationAndComments()
    {
        const string prefix = "func Read(flag: bool) -> int {\r\n\treturn match flag {\r\n\t\tfalse => 1 // keep\r\n";
        const string suffix = "\t}\r\n}";
        Check(prefix + suffix, prefix + "\t\ttrue" + Stub + "\r\n" + suffix);
    }

    [Theory]
    [InlineData("State", "union State {\n    case Some(value: int)\n    case None\n}", ".None", ".Some(let value)")]
    [InlineData("State", "enum State {\n    Off\n    On\n}", ".Off", ".On")]
    [InlineData("Value", "union Value(int | string)", "int v", "string v")]
    [InlineData("Node", "sealed record Node permits Case, Empty\nrecord Case(No: int) : Node\nrecord Empty : Node", "Case(let no)", "Empty")]
    [InlineData("Node", "sealed class Node permits ATypeSyntax, BTypeSyntax\nclass ATypeSyntax : Node\nclass BTypeSyntax : Node", "ATypeSyntax aType", "BTypeSyntax bType")]
    public void AddsAllCasesInOneEdit(string type, string declaration, string first, string second)
    {
        var prefix = $"func Read(value: {type}) {{\n    match value {{\n";
        var suffix = "    }\n}\n" + declaration;
        Check(prefix + suffix, prefix + "        " + first + Stub + "\n        " + second + Stub + "\n" + suffix);
    }

    [Theory]
    [InlineData("    _ => 3\n}", "}")]
    [InlineData("    _ => 3 // keep\n}", "    // keep\n}")]
    [InlineData("    _ => 3 }", "    }")]
    public void RemovesOnlyTheRedundantArm(string last, string expected)
    {
        const string prefix = "func Read(flag: bool) -> int {\n    return match flag {\n        true => 1\n        false => 2\n";
        Check(prefix + last + "\n}", prefix + expected + "\n}", "RemoveCatchAll");
    }

    [Fact]
    public void NullableClosedHierarchyKeepsNullSeparate()
    {
        const string prefix = "func Read(value: Node?) {\n    match value {\n";
        const string suffix = "    }\n}\nsealed class Node permits AType, BType\nclass AType : Node\nclass BType : Node";
        Check(prefix + suffix, prefix + "        AType aType" + Stub + "\n        BType bType" + Stub + "\n        null" + Stub + "\n" + suffix);
    }

    [Fact]
    public void CatchAllWithOneRemainingCaseKeepsItsBody()
    {
        const string prefix = "func Read(flag: bool) -> int {\n    return match flag {\n        true => 1\n        ";
        const string suffix = " => 2 // keep\n    }\n}";
        Check(prefix + "_" + suffix, prefix + "false" + suffix, "ReplaceCatchAll", simulateCatchAllReport: true);
    }

    [Fact]
    public void CatchAllWithSeveralRemainingCasesIsNotRemoved()
    {
        const string source = "func Read(flag: bool) -> int {\n    return match flag {\n        _ => 1\n    }\n}";
        Check(source, null, simulateCatchAllReport: true);
    }

    private static void Check(string source, string? expected, string key = "AddMissingArms", bool simulateCatchAllReport = false)
    {
        var workspace = new AdhocWorkspace();
        var document = workspace.CurrentSolution.AddProject("P").Projects.Single()
            .WithCompilationOptions(new CompilationOptions(OutputKind.DynamicallyLinkedLibrary))
            .AddMetadataReference(MetadataReference.CreateFromFile(typeof(object).Assembly.Location))
            .AddDocument("Main.rvn", SourceText.From(source));
        workspace.OpenSolution(document.Solution);
        var compilation = document.GetSemanticModelAsync().GetAwaiter().GetResult()!.Compilation;
        var provider = new MatchExhaustivenessCodeFixProvider();
        var diagnostics = compilation.GetDiagnostics().Where(d => provider.FixableDiagnosticIds.Contains(d.Id)).ToArray();
        if (simulateCatchAllReport)
        {
            // The editor can receive a stale redundant-arm report after another arm is removed.
            var span = new TextSpan(source.IndexOf("_ =>", StringComparison.Ordinal), 1);
            diagnostics = [Diagnostic.Create(CompilerDiagnostics.MatchExpressionCatchAllRedundant,
                Location.Create(document.SyntaxTree!, span))];
        }
        Assert.NotEmpty(diagnostics);
        var fixes = workspace.GetCodeFixes(document.Project.Id, [provider], diagnostics);
        if (expected is null)
        {
            Assert.Empty(fixes);
            return;
        }
        var action = Assert.Single(fixes).Action;
        Assert.Equal(nameof(MatchExhaustivenessCodeFixProvider) + "." + key, action.EquivalenceKey);
        var changed = action.GetChangedSolution(document.Solution).GetDocument(document.Id)!;
        Assert.Equal(expected, changed.Text.ToString());
        var updated = Compilation.Create("Updated", [changed.SyntaxTree!], compilation.References.ToArray(),
            new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        Assert.DoesNotContain(updated.GetDiagnostics(), d => d.Severity == DiagnosticSeverity.Error || provider.FixableDiagnosticIds.Contains(d.Id));
    }
}
