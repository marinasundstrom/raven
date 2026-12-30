using Raven.CodeAnalysis.Targets;

namespace Raven.CodeAnalysis.Tests.Symbols;

[Trait("Target", "Shared")]
public sealed class TargetDiagnosticContractTests
{
    [Fact]
    public void ConfigurationAbsenceAndDiagnosticIdentityArePreserved()
    {
        Assert.Null(TargetDiagnostics.InvalidConfiguration(null));
        var diagnostic = TargetDiagnostics.InvalidConfiguration("example")!;
        Assert.Equal("RAVT003", diagnostic.Id);
        Assert.Equal(DiagnosticSeverity.Error, diagnostic.Severity);
        Assert.Same(Location.None, diagnostic.Location);
        Assert.Equal("Target core configuration cannot be used: example.", diagnostic.GetMessage());
    }

    [Fact]
    public void TargetAndCleanupDiagnosticsRetainIdsAndLocations()
    {
        Assert.Equal(0, (int)TargetPlatform.DotNet);
        Assert.Equal(1, (int)TargetPlatform.NeoCLR);
        var unsupported = TargetDiagnostics.UnsupportedPlatform((TargetPlatform)42);
        Assert.Equal("RAVT005", unsupported.Id);
        Assert.Contains("42", unsupported.GetMessage());
        var location = Location.None;
        var cleanup = TargetDiagnostics.UnsupportedScopeExitCleanup(location);
        Assert.Equal("RAVT006", cleanup.Id);
        Assert.Same(location, cleanup.Location);
        var jump = TargetDiagnostics.JumpSkipsResourceInitialization(location);
        Assert.Equal("RAVT007", jump.Id);
        Assert.Same(location, jump.Location);
    }
}
