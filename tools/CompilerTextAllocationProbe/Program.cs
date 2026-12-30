using Raven.CodeAnalysis;
using Raven.CodeAnalysis.Diagnostics;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

if (args is ["--linq-fix"])
{
    foreach (var padding in new[] { 0, 16384 })
    {
        var workspace = new AdhocWorkspace();
        const string prefix = "import System.Linq.*\nfunc Read(xs: int[]) => xs.";
        var suffix = "\n//" + new string('x', padding);
        var document = workspace.CurrentSolution.AddProject("P").Projects.Single()
            .AddDocument("Main.rvn", SourceText.From(prefix + "ElementAt(0)" + suffix));
        workspace.OpenSolution(document.Solution);
        var rule = DiagnosticDescriptor.Create("RAV9014", "Prefer DU LINQ extensions", null,
            "", "Prefer '{0}' here.", "ErrorHandling", DiagnosticSeverity.Warning);
        var location = Location.Create(document.GetSyntaxTreeAsync().GetAwaiter().GetResult()!, new TextSpan(prefix.Length, "ElementAt".Length));
        Diagnostic[] diagnostics = [Diagnostic.Create(rule, location, "ElementAtOrError")];
        CodeFixProvider[] providers = [new PreferDuLinqExtensionsCodeFixProvider()];
        Solution Apply() => workspace.GetCodeFixes(document.Project.Id, providers, diagnostics)
            .Single().Action.GetChangedSolution(workspace.CurrentSolution);

        var expected = prefix + "ElementAtOrError(0, () => \"TODO: provide error\")" + suffix;
        if (Apply().GetDocument(document.Id)!.GetTextAsync().GetAwaiter().GetResult().ToString() != expected)
            throw new InvalidOperationException("Unexpected LINQ edit");

        Measure($"LINQ fix ({document.GetTextAsync().GetAwaiter().GetResult().Length} chars)", Apply);
    }
    return;
}

if (args is ["--workspace-syntax"])
{
    WorkspaceSyntaxProbe.Run();
    return;
}

var source = SourceText.From(string.Concat(Enumerable.Repeat("let identifier = 123456789\n", 2048)));
var change = new TextChange(new TextSpan(source.Length / 2, 1), "x");
var identifiers = string.Concat(Enumerable.Range(0, 256).Select(i => $"let identifier{i} = true\n"));
var multiline = "let text = \"\"\"\n" + string.Concat(Enumerable.Repeat("    some multiline content\n", 256)) + "    \"\"\"\n";
Measure($"source edit ({source.Length:N0} chars)", () => source.WithChange(change));
Measure("parse 256 identifier declarations", () => SyntaxTree.ParseText(identifiers));
Measure("parse 256 indented string lines", () => SyntaxTree.ParseText(multiline));

static void Measure(string name, Func<object> operation)
{
    for (var i = 0; i < 100; i++) GC.KeepAlive(operation());
    const int iterations = 500;
    for (var round = 0; round < 3; round++)
    {
        GC.Collect();
        GC.WaitForPendingFinalizers();
        GC.Collect();
        var before = GC.GetAllocatedBytesForCurrentThread();
        for (var i = 0; i < iterations; i++) GC.KeepAlive(operation());
        var allocated = GC.GetAllocatedBytesForCurrentThread() - before;
        Console.WriteLine($"{name}: {allocated / iterations} bytes/op (round {round + 1})");
    }
}
