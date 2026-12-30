using System.Diagnostics;

using Raven.CodeAnalysis;
using Raven.CodeAnalysis.Text;

internal static class WorkspaceSyntaxProbe
{
    private readonly record struct Query(AdhocWorkspace Workspace, ProjectId Project, DocumentId Document)
    {
        public void Run(bool malformed)
        {
            var diagnostics = Workspace.GetDocumentSyntaxDiagnostics(Project, Document);
            if (diagnostics.IsEmpty == malformed)
                throw new InvalidOperationException("Unexpected syntax diagnostic result.");
        }
    }

    public static void Run()
    {
        Console.WriteLine("request,source,round,bytesPerQuery,microsecondsPerQuery");
        foreach (var malformed in new[] { false, true })
        {
            var cached = CreateQuery(malformed);
            for (var i = 0; i < 10; i++)
                CreateQuery(malformed).Run(malformed);
            for (var i = 0; i < 250; i++)
                cached.Run(malformed);

            for (var round = 1; round <= 7; round++)
            {
                Measure("first", Enumerable.Range(0, 12).Select(_ => CreateQuery(malformed)).ToArray(), malformed, round);
                Measure("cached", Enumerable.Repeat(cached, 2000).ToArray(), malformed, round);
            }
        }
    }

    private static Query CreateQuery(bool malformed)
    {
        var workspace = new AdhocWorkspace();
        var project = workspace.CurrentSolution.AddProject("App").Projects.Single();
        for (var i = 1; i < 32; i++)
        {
            var text = SourceText.From($"class C{i} {{ func Value() -> int => {i} }}");
            project = project.AddDocument($"a{i}.rvn", text).Project;
        }

        var source = malformed ? "class Example { public func M() -> {} }" : "class Example {}";
        var document = project.AddDocument("main.rvn", SourceText.From(source));
        workspace.OpenSolution(document.Solution);
        return new Query(workspace, project.Id, document.Id);
    }

    private static void Measure(string request, Query[] inputs, bool malformed, int round)
    {
        GC.Collect();
        GC.WaitForPendingFinalizers();
        GC.Collect();
        var allocated = GC.GetAllocatedBytesForCurrentThread();
        var start = Stopwatch.GetTimestamp();
        foreach (var input in inputs)
            input.Run(malformed);
        var time = Stopwatch.GetElapsedTime(start);
        var bytes = GC.GetAllocatedBytesForCurrentThread() - allocated;
        var source = malformed ? "malformed" : "valid";
        Console.WriteLine(FormattableString.Invariant(
            $"{request},{source},{round},{bytes / inputs.Length},{time.TotalMicroseconds / inputs.Length:F4}"));
    }
}
