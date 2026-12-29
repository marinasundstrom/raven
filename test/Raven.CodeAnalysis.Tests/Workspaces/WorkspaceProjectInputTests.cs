using System.Runtime.Loader;

using Raven.CodeAnalysis.Diagnostics;
using Raven.CodeAnalysis.Syntax;
using Raven.CodeAnalysis.Text;

namespace Raven.CodeAnalysis.Tests.Workspaces;

[Trait("Target", "DotNet")]
public sealed class WorkspaceProjectInputTests : IDisposable
{
    private readonly DirectoryInfo _root = Directory.CreateTempSubdirectory("RavenProjectInputs-");

    public void Dispose() => _root.Delete(recursive: true);

    public sealed class Probe : DiagnosticAnalyzer
    {
        public override void Initialize(AnalysisContext context) { }
    }

    [Fact]
    public void MissingExtensionCanBeLoadedAfterBuild()
    {
        var path = Path.Combine(_root.FullName, "Extension.dll");
        Assert.ThrowsAny<Exception>(() => ExtensionAssemblyLoader.LoadFromPath(path));
        File.Copy(typeof(Probe).Assembly.Location, path);
        var assembly = ExtensionAssemblyLoader.LoadFromPath(path);
        Assert.NotSame(typeof(Probe).Assembly, assembly);
        var loadedType = assembly.GetType(typeof(Probe).FullName!, throwOnError: true)!;
        Assert.Same(typeof(DiagnosticAnalyzer), loadedType.BaseType);
    }

    [Fact]
    public void ConcurrentNormalizedPathsShareOneExtensionContext()
    {
        var path = typeof(Probe).Assembly.Location;
        var alias = Path.Combine(Path.GetDirectoryName(path)!, ".", Path.GetFileName(path));
        var loaded = Enumerable.Range(0, 12).AsParallel()
            .Select(i => ExtensionAssemblyLoader.LoadFromPath(i % 2 == 0 ? path : alias)).ToArray();
        Assert.All(loaded, item => Assert.Same(loaded[0], item));
        var context = AssemblyLoadContext.GetLoadContext(loaded[0]);
        Assert.NotSame(AssemblyLoadContext.Default, context);
        Assert.Equal($"Raven extension: {Path.GetFullPath(path)}", context!.Name);
        Assert.Same(typeof(DiagnosticAnalyzer), loaded[0].GetType(typeof(Probe).FullName!)!.BaseType);
    }

    [Fact]
    public void PreludePreservesOrderedUniqueImportsAndAliases()
    {
        var solution = new AdhocWorkspace().CurrentSolution.AddProject("App");
        var id = solution.Projects.Single().Id;
        var options = new ProjectPreludeOptions(false, [
            new(" System ", false, null), new("System.*", false, null),
            new("System.Math", true, null), new(" ", false, null),
            new(" System.Text.StringBuilder ", false, " Builder ")]);
        var updated = ProjectSystemGeneratedDocumentHelper.AddGeneratedPreludeDocument(
            solution, id, _root.FullName, "Prelude.g.rvn", options);
        var document = Assert.Single(updated.GetProject(id)!.Documents);
        var expected = string.Join(Environment.NewLine, "global {", "    import System.*",
            "    import System.Math.*", "}", "", "alias Builder = System.Text.StringBuilder", "");
        Assert.Equal(expected, document.Text.ToString());
        Assert.Equal(expected, File.ReadAllText(document.FilePath!));
        Assert.Empty(solution.GetProject(id)!.Documents);
    }

    [Fact]
    public void EmptyPreludeAndInvalidFrameworkProduceNoFiles()
    {
        var solution = new AdhocWorkspace().CurrentSolution.AddProject("App");
        var id = solution.Projects.Single().Id;
        Assert.Same(solution, ProjectSystemGeneratedDocumentHelper.AddGeneratedPreludeDocument(
            solution, id, _root.FullName, "Prelude.g.rvn", new ProjectPreludeOptions(false, [])));
        Assert.Same(solution, ProjectSystemGeneratedDocumentHelper.AddGeneratedTargetFrameworkAttributeDocumentIfNeeded(
            solution, id, _root.FullName, "Target.g.rvn", "invalid"));
        Assert.Empty(_root.GetFiles());
    }

    [Theory]
    [InlineData("TargetFramework")]
    [InlineData("System.Runtime.Versioning.TargetFrameworkAttribute")]
    public void FrameworkCheckUsesTheWorkspaceTree(string name)
    {
        var workspace = new AdhocWorkspace(new HostServices(new ExtraSourceProvider()));
        var doc = workspace.CurrentSolution.AddProject("App").Projects.Single()
            .AddDocument("custom.source", SourceText.From($"[assembly: {name}(\".NETCoreApp,Version=v11.0\")]"));
        Assert.NotNull(doc.SyntaxTree);
        var updated = ProjectSystemGeneratedDocumentHelper.AddGeneratedTargetFrameworkAttributeDocumentIfNeeded(
            doc.Solution, doc.Project.Id, _root.FullName, "Target.g.rvn", "net11.0");
        Assert.Same(doc.Solution, updated);
        Assert.Empty(_root.GetFiles());
    }

    [Fact]
    public void FrameworkAttributeIsGeneratedOnlyOnce()
    {
        var solution = new AdhocWorkspace().CurrentSolution.AddProject("App");
        var id = solution.Projects.Single().Id;
        Solution Generate(Solution input) => ProjectSystemGeneratedDocumentHelper.AddGeneratedTargetFrameworkAttributeDocumentIfNeeded(
            input, id, _root.FullName, "Target.g.rvn", "net11.0");
        var updated = Generate(solution);
        var document = Assert.Single(updated.GetProject(id)!.Documents);
        Assert.Contains("[assembly: TargetFramework(\".NETCoreApp,Version=v11.0\")]", document.Text.ToString());
        Assert.Equal(document.Text.ToString(), File.ReadAllText(document.FilePath!));
        Assert.Same(updated, Generate(updated));
    }

    [Fact]
    public void TraceIncludesSnapshotIdentitiesAndVersions()
    {
        var doc = new AdhocWorkspace().CurrentSolution.AddProject("App").Projects.Single()
            .AddDocument("main.rvn", SourceText.From("class C {}"));
        var project = doc.Project;
        Assert.Equal($"Solution: {doc.Solution.Id} (v{doc.Solution.Version}){Environment.NewLine}" +
            $"  Project: {project.Id} (v{project.Version}) - App{Environment.NewLine}" +
            $"    Document: {doc.Id} (v{doc.Version}) - main.rvn{Environment.NewLine}", DebugTrace.Describe(doc.Solution));
    }

    private sealed class ExtraSourceProvider : SyntaxTreeProvider
    {
        public override bool SupportsSyntaxTree(string name, string? filePath = null)
            => name.EndsWith(".source", StringComparison.Ordinal) || base.SupportsSyntaxTree(name, filePath);
    }
}
