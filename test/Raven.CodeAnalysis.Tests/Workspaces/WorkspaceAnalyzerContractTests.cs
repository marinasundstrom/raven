using Raven.CodeAnalysis.Diagnostics;

namespace Raven.CodeAnalysis.Tests;

[Trait("Target", "Shared")]
public sealed class WorkspaceAnalyzerContractTests
{
    private sealed class ExternalAnalyzer : DiagnosticAnalyzer
    {
        public override void Initialize(AnalysisContext context) { }
    }

    private sealed class EventSink : IWorkspaceEventSink
    {
        public WorkspaceEvent? Last { get; private set; }
        public void Report(WorkspaceEvent workspaceEvent) => Last = workspaceEvent;
    }

    [Fact]
    public void IdentifiesTheCompilerAssembly()
    {
        Assert.True(AnalyzerDiagnosticIdValidator.IsInternalAnalyzer(new UnusedLocalAnalyzer()));
        Assert.False(AnalyzerDiagnosticIdValidator.IsInternalAnalyzer(new ExternalAnalyzer()));
        Assert.Throws<ArgumentNullException>("analyzer", () => AnalyzerDiagnosticIdValidator.IsInternalAnalyzer(null!));
    }

    [Theory]
    [InlineData("RAV1000", true, true)]
    [InlineData("RAV9999", true, false)]
    [InlineData("RAV9999", false, true)]
    [InlineData("rav9999", false, false)]
    [InlineData("CUSTOM01", false, false)]
    [InlineData("", true, false)]
    public void ChecksReservedIds(string id, bool isInternal, bool rejected)
    {
        void Validate() => AnalyzerDiagnosticIdValidator.Validate("Package.Rule", id, isInternal);
        if (!rejected)
        {
            Validate();
            return;
        }

        var error = Assert.Throws<InvalidOperationException>(Validate);
        Assert.Contains("Package.Rule", error.Message);
        Assert.Contains(id, error.Message);
    }

    [Fact]
    public void ReportsAnalyzerNameAndCompilerDiagnostic()
    {
        var descriptor = CompilerDiagnostics.GetDescriptor("RAV1000")!;
        var diagnostic = Diagnostic.Create(descriptor, Location.None);
        var analyzer = new ExternalAnalyzer();
        var error = Assert.Throws<InvalidOperationException>(() =>
            AnalyzerDiagnosticIdValidator.Validate(analyzer, diagnostic, false));
        Assert.Contains(typeof(ExternalAnalyzer).FullName!, error.Message);
        Assert.Contains(descriptor.Id, error.Message);
        Assert.Throws<ArgumentNullException>("diagnostic", () =>
            AnalyzerDiagnosticIdValidator.Validate(analyzer, null!, false));
    }

    [Fact]
    public void EventsAllowMissingProjectAndDocumentNames()
    {
        var sink = new EventSink();
        IWorkspaceEventSink receiver = sink;
        var item = new WorkspaceEvent("diagnostics", null, null, 2.5, "ok");
        receiver.Report(item);
        Assert.Same(item, sink.Last);
        Assert.Equal(item, item with { Detail = "ok" });
        Assert.NotEqual(item, item with { DocumentPath = "a.rvn" });
    }

    [Fact]
    public void ChangeKindsRetainPublishedValues()
    {
        Assert.Equal(0, (int)WorkspaceChangeKind.SolutionAdded);
        Assert.Equal(5, (int)WorkspaceChangeKind.ProjectAdded);
        Assert.Equal(11, (int)WorkspaceChangeKind.DocumentChanged);
        Assert.Equal(16, (int)WorkspaceChangeKind.AdditionalDocumentReloaded);
    }
}
