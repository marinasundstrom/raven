using System;
using System.IO;
using System.Linq;

using Raven.CodeAnalysis;
using Raven.CodeAnalysis.Text;

using Xunit;

namespace Raven.CodeAnalysis.Tests;

public class SolutionProjectPersistenceTests
{
    [Fact]
    public void SaveDocumentAcceptsBareFileName()
    {
        var ws = new AdhocWorkspace();
        var project = ws.CurrentSolution.AddProject("App").Projects.Single();
        var document = project.AddDocument("App.rvn", SourceText.From("class App {}"));
        var file = Guid.NewGuid().ToString("N") + ".rvn";
        try
        {
            document.SaveDocument(file);
            Assert.Equal("class App {}", File.ReadAllText(file));
        }
        finally
        {
            File.Delete(file);
        }
    }

    [Fact]
    public void ConversionPreservesProjectGraphAndIsolatesChanges()
    {
        var ws = new AdhocWorkspace();
        var original = ws.CurrentSolution;
        var app = ProjectId.CreateNew(original.Id);
        var library = ProjectId.CreateNew(original.Id);
        var document = DocumentId.CreateNew(library);
        ws.OpenSolution(original.AddProject(library, "Library")
            .WithTargetFramework(library, "net10.0")
            .AddDocument(document, "Library.rvn", SourceText.From("class Before {}"))
            .AddProject(app, "App")
            .AddProjectReference(app, new ProjectReference(library)));

        var raven = ws.ToRavenWorkspace();
        var snapshot = raven.CurrentSolution;
        Assert.Same(raven, snapshot.Workspace);
        Assert.Same(raven.Services, snapshot.Services);
        Assert.Equal(library, Assert.Single(snapshot.GetProject(app)!.ProjectReferences).ProjectId);
        Assert.Equal("net10.0", snapshot.GetProject(library)!.TargetFramework);
        Assert.NotSame(ws.CurrentSolution.GetProject(library), snapshot.GetProject(library));
        raven.TryApplyChanges(snapshot.WithDocumentText(document, SourceText.From("class After {}")));
        Assert.Equal("class After {}", raven.CurrentSolution.GetDocument(document)!.Text.ToString());
        Assert.Equal("class Before {}", ws.CurrentSolution.GetDocument(document)!.Text.ToString());
    }

    [Fact]
    public void AdHocWorkspace_SaveDocument_WritesFile()
    {
        var ws = new AdhocWorkspace();
        var solution = ws.CurrentSolution;
        var projectId = ProjectId.CreateNew(solution.Id);
        solution = solution.AddProject(projectId, "App");
        var docId = DocumentId.CreateNew(projectId);
        solution = solution.AddDocument(docId, "Program.rvn", SourceText.From("print"));
        ws.TryApplyChanges(solution);
        var doc = ws.CurrentSolution.GetDocument(docId)!;
        var dir = Path.Combine(Path.GetTempPath(), Guid.NewGuid().ToString());
        Directory.CreateDirectory(dir);
        var path = Path.Combine(dir, "Program.rvn");
        try
        {
            doc.SaveDocument(path);
            Assert.Equal("print", File.ReadAllText(path));
        }
        finally
        {
            Directory.Delete(dir, true);
        }
    }

    [Fact]
    public void ToRavenWorkspace_CopiesProjects()
    {
        var ws = new AdhocWorkspace();
        var solution = ws.CurrentSolution;
        var projectId = ProjectId.CreateNew(solution.Id);
        solution = solution.AddProject(projectId, "App");
        var docId = DocumentId.CreateNew(projectId);
        solution = solution.AddDocument(docId, "Program.rvn", SourceText.From("print"));
        ws.TryApplyChanges(solution);

        var raven = ws.ToRavenWorkspace();
        var proj = raven.CurrentSolution.Projects.Single();
        Assert.Equal("App", proj.Name);
        Assert.Single(proj.Documents);
        Assert.Equal("Program.rvn", proj.Documents.Single().Name);
    }

    [Fact]
    public void Project_WithCompilationOptions_UpdatesSolution()
    {
        var ws = RavenWorkspace.Create();
        var projectId = ws.AddProject("App");
        var project = ws.CurrentSolution.GetProject(projectId)!;
        var updated = project.WithCompilationOptions(new CompilationOptions(OutputKind.DynamicallyLinkedLibrary));
        ws.TryApplyChanges(updated.Solution);
        var result = ws.CurrentSolution.GetProject(projectId)!;
        Assert.Equal(OutputKind.DynamicallyLinkedLibrary, result.CompilationOptions?.OutputKind);
        var comp = ws.GetCompilation(projectId);
        Assert.Equal(OutputKind.DynamicallyLinkedLibrary, comp.Options.OutputKind);
    }
}
